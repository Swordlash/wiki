-- | The host's side of the plugins' capabilities ("Wiki.Plugin"): the
-- records of functions a plugin gets, made from the application's classes
-- and the views' context. The editor and the settings page make them as
-- they render, for one plugin; a plugin never imports this module.
module Wiki.App.Plugin.Host
  ( capabilities
  , documentOf
  , childRead
  , ownPages
  , ownSetTasks
  , ownWrite
  , writeUnder
  , writeTries
  , ownPersonal
  , unreachedOf
  )
where

import Control.Monad.IO.Unlift (MonadUnliftIO, withRunInIO)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime)
import Protolude
import Web.DOM.Internal.Types (Element)
import Wiki.Api.Plugins (PluginId (..))
import Wiki.App.Assistant (MonadAssistant (..), closeKeyOwner, openKeyOwner)
import Wiki.App.Assistant.Sync (MonadVault, Owned, owned)
import Wiki.App.Backend (MonadLoad (..), MonadWiki (..), Session (..), WikiError (..))
import Wiki.App.Backend.Encrypted (KeyState (..), keyStateText)
import Wiki.App.Editor.Browser (currentText, focusText, proposeEdit, trackedChanges)
import Wiki.App.Plugin.Host.Secrets (loadLocal, putSecret, readSecretsHere, refreshSecrets, removeSecret, saveLocal)
import Wiki.App.Route (Route (PermanentLink, UserSettings), SettingsSection (AssistantSection, PluginsSection, ProfileSection, SecuritySection), pageRoute)
import Wiki.App.View.Common (Context (..), errorMessage, findSpace, mayEdit, ownSpace, spacePathOf)
import Wiki.App.View.SecretField qualified as SecretField
import Wiki.App.View.Ticking (clicksWritten)
import Wiki.Core.Id (PageId, SpaceId, UserId)
import Wiki.Core.Notification (PageLocation (..))
import Wiki.Core.Page (Page (..), PageSummary (..), summaryOf)
import Wiki.Core.PageKind (PageKind)
import Wiki.Core.PageKind qualified as Kind
import Wiki.Core.Slug (Slug)
import Wiki.Core.Space (Space (..), pagePath)
import Wiki.Core.User (User (..))
import Wiki.Plugin (Capabilities (..), Child (..), Document (..), Link, Local (..), Manifest (..), OwnPage (..), OwnPages (..), PageText (..), PageWrite (..), Personal (..), SecretField (..), Secrets (..), Target (..), TaskRefusal (..), Unavailable (..), Unreached (..), WriteFailure (..))
import Wiki.Plugin.Capability.Assistant (AssistantCapabilities (..), Models (..))
import Wiki.Plugin.Internal.Link (linkTo)
import Wiki.Plugin.Internal.Ref (PageRef (..))

-- | The capabilities of one plugin, by its manifest, in a view with this
-- context. A plugin's settings are the writing assistant's own section
-- for the assistant, and the section "Plugins" for every other plugin,
-- which shows each one's options after its list.
--
-- The plugin's secrets and its cache are the reader's: the user signed in
-- in the context, closed over with the plugin's manifest. The field of a
-- secret is made for the same reader, and its slot names the session's
-- number ('Wiki.App.Plugin.FieldSlot'): when the reader changes, a new
-- field is mounted.
capabilities :: (Typeable m, MonadAssistant m, MonadVault m, MonadUnliftIO m) => Context -> Manifest -> Capabilities m
capabilities context manifest =
  Capabilities
    { here = assistantHere
    , secure = secureContext
    , -- The assistant's settings have a section of their own; every other
      -- plugin's options are under "Plugins".
      optionsLink = linkTo context.router (UserSettings (if manifest.id == PluginId "assistant" then AssistantSection else PluginsSection))
    , secrets =
        Secrets
          { get = maybe (pure (Left NoUser)) (\u -> ownedFor u (readSecretsHere u manifest)) user
          , refresh = for_ user (\u -> ownedFor u (refreshSecrets u manifest))
          , put = \name value -> maybe (pure (Left signedOut)) (\u -> ownedFor u (putSecret u manifest name value)) user
          , remove = \name -> maybe (pure (Left signedOut)) (\u -> ownedFor u (removeSecret u manifest name)) user
          , field = SecretField {component = SecretField.component user manifest (linkTo context.router (UserSettings SecuritySection)), reader = (context.sessionNumber, user)}
          , changes = secretsChanges
          }
    , local =
        Local
          { load = maybe (pure Nothing) (\u -> loadLocal u manifest.id) user
          , save = \v -> maybe (pure (Left signedOut)) (\u -> saveLocal u manifest.id v) user
          }
    , assistant =
        AssistantCapabilities
          { models =
              Models
                { scripted = scriptedInstalled
                , prepare = prepareAssistant
                , open = openTalk
                , say = sayTo
                , answer = answerCall
                , stop = stopTalk
                , close = closeTalk
                , check = checkKey
                , list = listModels
                }
          , services = context.session.assistantServices
          }
    }
  where
    user = (\u -> u.id) <$> context.session.user
    signedOut = "Nobody is signed in."

-- | Run an operation of the user's vault with the keys it registers in
-- the page under an owner of its own, let go when it ends, however it
-- ends: a plugin's handler cut off while it waits (its view closed) leaves
-- no key of it in the page.
ownedFor :: (MonadUnliftIO m) => UserId -> Owned m a -> m a
ownedFor u act = withRunInIO (\run -> bracket (openKeyOwner u) closeKeyOwner (\o -> run (owned o act)))

-- | The editor's text, reached through CodeMirror's host element
-- ("Wiki.App.Editor.Browser").
documentOf :: Element -> Document
documentOf host =
  Document
    { text = currentText host
    , focus = focusText host
    , propose = proposeEdit host
    , tracked = trackedChanges host
    }

-- | The read of a page under the page a kind's surface shows
-- ("Wiki.Plugin"'s 'Wiki.App.Plugin.Child'): the page at this path of
-- its space, as the page view reads a page ('getPage'), decrypted in this
-- browser in an encrypted space. A page found at the path that is not the
-- one with this id (the page moved, and another took its place since the
-- list was read) is refused. What the backend cannot reach is an answer
-- too ('attempt'), so that the read always answers. A read records nothing
-- on the server.
--
-- The read always asks the server. On the route the page started at, the
-- HTTP backend answers page content from what it read before, refusals
-- and older versions of a page included, so that the program's first
-- render matches the page the server rendered; a read of a day's page
-- needs the page as it is now, not a copy (one kept from a failed read,
-- or of a version the list read since has passed). So the read first ends
-- that keeping ('endPreload'), as the live preview does when its page's
-- attachments change. That is safe: a kind's surface reads its pages only
-- after its first render, once the browser has drawn what it shows (the
-- calendar, once its month tells its range), when the page the server
-- rendered has long been taken over; ending the keeping again is cheap
-- (it drops the page content kept, which there is no more of, and tells
-- no view), and from then on the tab reads page content from the server,
-- as it does after any first move to another address.
childRead :: (MonadLoad m) => SpaceId -> [Slug] -> PageId -> m (Either Text PageText)
childRead space path pid = do
  endPreload
  attempt (getPage space path) <&> \case
    Right (Right p)
      | p.id == pid -> Right PageText {id = p.id, title = p.title, body = p.body, updatedAt = p.updatedAt}
      | otherwise -> Left "Another page is at this page's address now."
    Right (Left e) -> Left (errorMessage e)
    Left e -> Left (errorMessage e)

-- | The reads of the pages of a plugin's own kind, for a section of the
-- start page ("Wiki.Plugin"'s 'OwnPages'), in a view with this context.
-- The kind is the plugin's 'Wiki.App.Plugin.KindView''s; a plugin that
-- brings none is answered 'Gone' for every page.
--
-- A page is looked for in the space it was last known in, and when it is
-- not there (moved, or no space was known), where the server says it is
-- now ('pageLocation'). Each space is listed once a call, whatever the
-- number of pages asked for in it. The lists are the space's lists as the
-- calendar's own page reads them ('listPages'): in an encrypted space, the
-- titles decrypted in this browser. Nothing here asks the reader anything:
-- a space whose key this browser cannot open without them gives 'KeyNeeded'.
ownPages :: (MonadLoad m) => Context -> Maybe PageKind -> OwnPages m
ownPages context kind =
  OwnPages
    { list = \wanted -> maybe (pure (Map.fromList [(p, Left Gone) | (p, _) <- wanted])) (\k -> ownList context k wanted) kind
    , readPage = \r -> childRead r.space r.path r.page
    , setTasks = \r base clicks -> maybe (pure (Left (NotSaved "This plugin brings no kind of page."))) (\k -> ownSetTasks k r base clicks) kind
    , link = \r -> linkTo context.router (pageRoute r.spacePath r.path)
    , permanent = \p -> linkTo context.router (PermanentLink p Nothing)
    }

-- | The pages asked for, each of this kind, with the pages directly under
-- it, or why it cannot be given ('ownPages').
ownList :: (MonadLoad m) => Context -> PageKind -> [(PageId, Maybe SpaceId)] -> m (Map PageId (Either Unreached OwnPage))
ownList context kind wanted = do
  endPreload
  hinted <- foldM listOnce mempty [s | (_, Just s) <- wanted]
  Map.fromList . snd <$> foldM findOne (hinted, []) wanted
  where
    -- A space's pages, read once a call.
    listOnce known sid
      | Map.member sid known = pure known
      | otherwise = (\r -> Map.insert sid r known) . join <$> attempt (listPages sid)
    -- A page found in the space it was known in; otherwise (not there, no
    -- space known, or that space's list failed, for its key or anything
    -- else) looked for where the server says it is now: one
    -- 'pageLocation' a page, and its space listed, asked of the server
    -- when this tab does not list it.
    findOne (known, found) (p, hint) = case hint >>= \sid -> (sid,) <$> Map.lookup sid known of
      Just (sid, Right ps) | any (\x -> x.id == p) ps, Just space <- find (\x -> x.id == sid) context.spaces -> pure (known, found <> [(p, ownPageIn context kind space (spacePathOf context.spaces sid) ps p)])
      _ ->
        join <$> attempt (pageLocation p) >>= \case
          Left e -> pure (known, found <> [(p, Left (if gone e then Gone else unreachedOf e))])
          Right at -> do
            space <- case lastMay =<< findSpace context.spaces at.space of
              Just s -> pure (Right s)
              Nothing -> join <$> attempt (getSpace at.space)
            case space of
              Left e -> pure (known, found <> [(p, Left (if gone e then Gone else unreachedOf e))])
              Right s -> do
                known' <- listOnce known s.id
                pure
                  ( known'
                  , found <> [(p, maybe (Left Gone) (either (\e -> Left (if gone e then Gone else unreachedOf e)) (\ps -> ownPageIn context kind s at.space ps p)) (Map.lookup s.id known'))]
                  )
    gone e = e == NotFound || e == Forbidden

-- | A page of the kind in its space's list ('ps'), as 'OwnPages''s @list@
-- gives it, if it is there and of the kind: with its reference, whether
-- the reader may edit the space, and the pages directly under it.
ownPageIn :: Context -> PageKind -> Space -> [Slug] -> [PageSummary] -> PageId -> Either Unreached OwnPage
ownPageIn context kind space spacePath ps p = case find (\x -> x.id == p) ps of
  Just page
    | page.kind /= kind -> Left (NotOwnKind page.title)
    | otherwise ->
        let index = Map.fromList [(x.id, x) | x <- ps]
            refOf pid =
              let path = fromMaybe [] (pagePath space (`Map.lookup` index) pid)
               in PageRef {space = space.id, spacePath, path, page = pid}
         in Right OwnPage {page, ref = refOf page.id, mayEdit = mayEdit context space.id, under = [(c, refOf c.id) | c <- ps, c.parent == Just page.id]}
  Nothing -> Left Gone

-- | What a plugin of this kind may make in the reader's personal space
-- ("Wiki.Plugin"'s 'Personal'), in a view with this context; or, for a
-- plugin that brings no kind of page or while the reader has no personal
-- space enabled ('ownSpace'), the link to the settings' "Profile", where
-- the reader enables it.
--
-- 'make' is the call "New page" makes ('createPageOf'), with the kind,
-- the space and the parent (none: the top of the space) chosen here, and
-- the backend's checks of a page made. It answers the ids the create gave:
-- the page's, and its space's.
ownPersonal :: (MonadLoad m) => Context -> Maybe PageKind -> Either Link (Personal m)
ownPersonal context kind = maybeToRight (linkTo context.router (UserSettings ProfileSection)) $ do
  k <- kind
  space <- ownSpace context
  let spacePath = spacePathOf context.spaces space.id
      listed = join <$> attempt (listPages space.id)
      -- Every page of the kind in the space, wherever it is, but a
      -- template.
      tops ps = [o | x <- ps, x.kind == k, not x.template, Right o <- [ownPageIn context k space spacePath ps x.id]]
  pure
    Personal
      { pages = endPreload >> (bimap errorMessage tops <$> listed)
      , make = \title body -> do
          endPreload
          attempt (createPageOf k space.id Nothing title body) <&> \case
            Right (Right made) -> Right (made.id, made.space)
            Right (Left e) -> Left (errorMessage e)
            Left e -> Left (errorMessage e)
      }

-- | 'OwnPages''s @setTasks@ for a plugin of this kind: the boxes of tasks
-- set on a page directly under a page of the kind, on the version the
-- ticks were made on, and nothing else.
--
-- The page is read again at its reference. A page no longer there, or
-- another page at its address, is 'Changed' with no page. A page saved
-- since the version named is 'Changed' with the page as it is. A page that
-- is not directly under a page of the kind (its parent read at the path
-- above) is refused. The clicks are written as the page view writes them
-- ("Wiki.App.View.Ticking"'s 'clicksWritten'), and the text is saved on
-- that version with 'savePageKeepingDraft', the page view's own save but
-- for the draft: in a plain space through the guard of a plain write, in
-- an encrypted space sealed with the page's key this browser holds. A save refused because the page
-- was saved since is 'Changed' with no page. Clicks that change no box save
-- nothing, and the answer is the page as read. The save leaves the
-- reader's draft of the page as it is ('savePageKeepingDraft'), which the
-- editor then offers, as after anyone's save.
ownSetTasks :: (MonadLoad m) => PageKind -> PageRef -> UTCTime -> [(Int, Bool)] -> m (Either TaskRefusal PageText)
ownSetTasks kind r base clicks = do
  endPreload
  attempt (getPage r.space r.path) >>= \case
    Right (Right p)
      | p.id /= r.page -> pure (Left (Changed Nothing))
      | p.updatedAt /= base -> pure (Left (Changed (Just (textOf p))))
      | otherwise ->
          underOwnKind p >>= \case
            False -> pure (Left (NotSaved "This page is not directly under a page of this plugin's kind."))
            True -> case clicksWritten p.body clicks of
              Left why -> pure (Left (NotSaved why))
              Right body
                | body == p.body -> pure (Right (textOf p))
                -- The reader's draft of the page stays as it is: the
                -- server keeps it in the save's transaction.
                | otherwise ->
                    attempt (savePageKeepingDraft p.id base p.title body) <&> \case
                      Right (Right saved) -> Right (textOf saved)
                      Right (Left (Conflict _)) -> Left (Changed Nothing)
                      Right (Left e) -> Left (NotSaved (errorMessage e))
                      Left e -> Left (NotSaved (errorMessage e))
    Right (Left NotFound) -> pure (Left (Changed Nothing))
    Right (Left e) -> pure (Left (NotSaved (errorMessage e)))
    Left e -> pure (Left (NotSaved (errorMessage e)))
  where
    textOf p = PageText {id = p.id, title = p.title, body = p.body, updatedAt = p.updatedAt}
    -- The page's parent, at the path above it, is of the kind.
    underOwnKind p = case (p.parent, initMay r.path) of
      (Just parent, Just above) ->
        attempt (getPage r.space above) <&> \case
          Right (Right q) -> q.id == parent && q.kind == kind
          _ -> False
      _ -> pure False

-- | 'KindInput''s @write@ for the surface of a plugin of this kind,
-- mounted on the page at this reference ("Wiki.Plugin"'s
-- 'PageWrite'): 'writeUnder', with the page written given as a 'Child' of
-- that page. The child's link is made with the context's router, and its
-- read is 'childRead' at the page's path.
--
-- The page view builds it only for the surface of a plugin that is on for
-- the reader, and unmounts that surface when the plugin goes off. So the
-- host does not check here that the plugin is on. A write already out
-- when the plugin goes off is not stopped by the host.
--
-- Nor does the host check again the chain of versions of a page of an
-- encrypted space ("Wiki.App.Backend.Encrypted"'s @chainProblem@) after
-- its own read of the page: the page view gives the surface no right to
-- edit while the page shown has such a problem ('KindInput''s @mayEdit@),
-- and a problem found only between that check and this write is left
-- out.
ownWrite :: (MonadLoad m) => Context -> PageKind -> PageRef -> PageWrite -> m (Either WriteFailure (Child m))
ownWrite context kind at w = writeUnder kind at w <&> fmap childOf
  where
    childOf (p, path) =
      Child
        { page = summaryOf p
        , link = linkTo context.router (pageRoute (spacePathOf context.spaces at.space) path)
        , readText = childRead at.space path p.id
        }

-- | The host's write of a page directly under a page of a plugin's kind:
-- the page at this reference, which the plugin's surface is mounted on.
-- The answer is the page written, at its new version, and its path in the
-- space; or why there is no page to give ('WriteFailure'), in words for
-- the reader: 'Refused' when nothing was written, 'Unconfirmed' when the
-- create or the save was sent and its answer did not arrive.
--
-- The rule: a plugin writes only a page directly under a page of its own
-- kind, which is the page its surface is mounted on, and never a
-- template. The plugin names a title, a 'Target' and a change; the host
-- chooses the space and the parent. The host checks the kind, the parent
-- and the template flag when the write runs, before the save, not in the
-- save's transaction: a page turned into a document, or a target made a
-- template, between the check and the save is still written once. This
-- gap is accepted, as for 'ownSetTasks'.
--
-- The write's title is trimmed first, as a create stores a title (the
-- in-memory backend, the server, and the sealed create of an encrypted
-- space all trim it and change nothing else), so that the title looked for
-- is the title a page made by the same write has. A title that is blank
-- once trimmed is refused before anything is read, for 'Exactly' too.
--
-- The pages a write may target are the pages directly under the kind's
-- page that are not templates. The budget's sheet lists its months from
-- the same pages ("Wiki.Plugin.Budget.Surface"'s @machineInput@), of any
-- kind, and keeps those whose title names a month. That last test
-- is the plugin's own: the plugin asks for a title its list reads as a
-- month. The host compares a page's title trimmed with the write's title
-- trimmed. A page's stored title can have blanks around it: an import
-- stores an archive's titles as they are. The sheet's list reads such a
-- title as a month ('Wiki.Plugin.Budget.Sums.monthOfTitle' trims it), so the
-- host takes the page as the month's page too, and makes no second one.
--
-- One try goes as follows. The backend's preload is ended first, as for
-- every read of a plugin ('childRead'). The kind's page is read at its
-- path: another page there, or a page no longer of the kind, refuses the
-- write. The space's pages are listed again, since the page view's list
-- is older than the write, and the target is looked for among the pages
-- directly under the kind's page, in the space's order. 'FirstTitled' is
-- the first whose title is the write's, compared trimmed, that is not a
-- template;
-- 'Exactly' is that page. A target found is
-- read at its path and must still be that page, directly under the kind's
-- page. A 'FirstTitled' target whose read shows another title, or a
-- template, changed since the list: the try ends and the next one starts
-- from the list. An 'Exactly' target is named by id, and its read must
-- still show the write's title, compared trimmed as for 'FirstTitled':
-- the title can say what the text means (a budget's month's page names
-- the month a row's day number is of), and a page renamed since the
-- plugin read it is another thing now. Its read showing another title, or
-- a template, refuses the write. An 'ExactlyAt' target is an 'Exactly'
-- one whose read must also show the version the plugin read: another
-- version refuses the write with the plugin's words. The change is
-- applied to the two texts. A text equal to the page's saves nothing, and
-- the answer is the page as read. Otherwise it is saved on the version
-- read with 'savePageKeepingDraft': the reader's draft of the page stays,
-- and in an encrypted space the save is sealed with the page's key this
-- browser holds after the read. A 'FirstTitled' target not found is made
-- under the kind's page, a document with the write's title and the change
-- of no text as its first text: one request ('createPageOf', sealed in an
-- encrypted space). An 'Exactly' target not found is refused, and nothing
-- is made.
--
-- A save answered 'Conflict' is tried again, from the start, when a read
-- of the page shows another version than the one saved on: someone saved
-- the page in between. A write to an 'ExactlyAt' target is refused then,
-- with its own words: the page is no longer at the version it is bound
-- to. A 'Conflict' can mean other things (a sealed page
-- without its key, a space no longer encrypted), and then the page's
-- version is the same, and the write is refused with the conflict's
-- words. At most 'writeTries' tries are made, counting the tries started
-- again for a target renamed or made a template; at the bound the write
-- is refused, and says that the page kept changing. Any other refusal of
-- the backend ('Stale' included) is the answer at once. A create is never
-- tried again. Nothing reloads the shell after a create.
--
-- Which failures are which ('WriteFailure'): a failure of a read (the
-- kind's page, the list, the target) is 'Refused', since nothing was sent
-- to write. So is every refusal the server gives a create or a save
-- ('NotFound', 'Forbidden', 'Conflict', 'Stale', 'Invalid'): the server
-- answered, and wrote nothing. A create or a save answered 'Unreachable'
-- is 'Unconfirmed': the server may have written it and then failed to
-- answer, or the answer was lost on the way. The HTTP backend gives
-- 'Unreachable' alike for a request it could not send and for one whose
-- answer did not arrive, so the host cannot tell them apart.
writeUnder :: forall m. (MonadLoad m) => PageKind -> PageRef -> PageWrite -> m (Either WriteFailure (Page, [Slug]))
writeUnder kind at w
  | T.null title = pure (refused "A page's title cannot be blank.")
  | otherwise = tryWrite 1
  where
    -- The write's title as a create stores it: trimmed.
    title = T.strip w.title
    tryWrite :: Int -> m (Either WriteFailure (Page, [Slug]))
    tryWrite n = do
      endPreload
      readAt at.path >>= \case
        Left NotFound -> pure (refused ownMoved)
        Left e -> pure (refused (errorMessage e))
        Right own
          | own.id /= at.page -> pure (refused ownMoved)
          | own.kind /= kind -> pure (refused "This page is no longer of this plugin's kind, so nothing was written under it.")
          | otherwise ->
              join <$> attempt (listPages at.space) >>= \case
                Left e -> pure (refused (errorMessage e))
                Right ps -> case find (isTarget own) ps of
                  Nothing -> case w.target of
                    FirstTitled -> create own
                    _ -> pure (refused targetGone)
                  Just found -> changeFound n own (at.path <> [found.slug]) found.id
    -- The target among the pages directly under the kind's page. A
    -- template of the title is passed over; a template named exactly is
    -- found, and refused on its read.
    isTarget own c =
      c.parent == Just own.id && case w.target of
        FirstTitled -> T.strip c.title == title && not c.template
        Exactly p -> c.id == p
        ExactlyAt p _ _ -> c.id == p
    -- The target read at its path, still the page found and still directly
    -- under the kind's page; its text changed and saved. A 'FirstTitled'
    -- target renamed or made a template since the list is looked for again.
    changeFound n own path pid =
      readAt path >>= \case
        Left NotFound -> pure (refused targetGone)
        Left e -> pure (refused (errorMessage e))
        Right p
          | p.id /= pid || p.parent /= Just own.id -> pure (refused targetGone)
          | FirstTitled <- w.target, T.strip p.title /= title || p.template -> again n title
          | p.template -> pure (refused isTemplate)
          | T.strip p.title /= title -> pure (refused renamed)
          | ExactlyAt _ seen why <- w.target, p.updatedAt /= seen -> pure (refused why)
          | otherwise -> case w.change own.body (Just p.body) of
              Left why -> pure (refused why)
              Right body
                | body == p.body -> pure (Right (p, path))
                | otherwise ->
                    join <$> attempt (savePageKeepingDraft p.id p.updatedAt p.title body) >>= \case
                      Right saved -> pure (Right (saved, path))
                      -- Saved by someone else in between only when a
                      -- read shows another version of the same page. A
                      -- write bound to the version read ('ExactlyAt') is
                      -- refused then, with its own words.
                      Left (Conflict why) ->
                        readAt path >>= \case
                          Right q
                            | q.id == p.id && q.updatedAt /= p.updatedAt -> case w.target of
                                ExactlyAt _ _ changed -> pure (refused changed)
                                _ -> again n p.title
                          _ -> pure (refused why)
                      Left e -> pure (Left (sentFailure e))
    -- The next try, or the refusal at the bound, which names the page by
    -- this title.
    again n name
      | n < writeTries = tryWrite (n + 1)
      | otherwise = pure (refused ("The page “" <> name <> "” kept changing while this was written, so nothing was written."))
    -- The target made under the kind's page, with its first text.
    create own = case w.change own.body Nothing of
      Left why -> pure (refused why)
      Right body ->
        join <$> attempt (createPageOf Kind.Document at.space (Just own.id) title body) <&> \case
          Right made -> Right (made, at.path <> [made.slug])
          Left e -> Left (sentFailure e)
    readAt path = join <$> attempt (getPage at.space path)
    refused = Left . Refused
    ownMoved = "This page was moved or deleted since it was shown, so nothing was written under it."
    targetGone = "The page moved or was deleted, so nothing was written."
    isTemplate = "The page is a template, so nothing was written."
    renamed = "This page was renamed, so nothing was written."

-- | The 'WriteFailure' of a create or a save of 'writeUnder' that failed.
-- 'Unreachable' is 'Unconfirmed': the request may have reached the server
-- and been written, and only its answer been lost. Every other
-- 'WikiError' is the server's refusal, and 'Refused'.
sentFailure :: WikiError -> WriteFailure
sentFailure = \case
  Unreachable why -> Unconfirmed ("The wiki's server did not answer (" <> why <> "), so it is not known whether the page was written. Look at the page before writing again.")
  e -> Refused (errorMessage e)

-- | How many times 'writeUnder' tries a write whose save found the page
-- saved by someone else since its read, as an edit of a plugin's options
-- is tried ("Wiki.App.Backend.Plugins").
writeTries :: Int
writeTries = 3

-- | Why a list of a space failed, as 'OwnPages' says it: 'Gated' for an
-- encrypted space that asks each time it is opened; 'KeyNeeded' for an
-- encrypted space whose key this browser cannot open without the reader,
-- by the reason the backend gives ("Wiki.App.Backend.Encrypted"'s
-- 'keyStateText'); 'Unlisted' for anything else.
unreachedOf :: WikiError -> Unreached
unreachedOf = \case
  Invalid why
    | why == keyStateText ConfirmFirst -> Gated
    | why `elem` map keyStateText [NeedsHttps, SignInFirst, KeysLocked, WaitingForKey] -> KeyNeeded why
  e -> Unlisted (errorMessage e)
