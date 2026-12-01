-- | The host's side of the plugins' capabilities ("Wiki.App.Plugin"): the
-- records of functions a plugin gets, made from the application's classes
-- and the views' context. The editor and the settings page make them as
-- they render, for one plugin; a plugin never imports this module.
module Wiki.App.Plugin.Host
  ( capabilities
  , documentOf
  , childRead
  , ownPages
  , ownSetTasks
  , ownPersonal
  , unreachedOf
  )
where

import Control.Monad.IO.Unlift (MonadUnliftIO, withRunInIO)
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime)
import Protolude
import Web.DOM.Internal.Types (Element)
import Wiki.Api.Plugins (PluginId (..))
import Wiki.App.Assistant (MonadAssistant (..), closeKeyOwner, openKeyOwner)
import Wiki.App.Assistant.Sync (MonadVault, Owned, owned)
import Wiki.App.Backend (MonadLoad (..), MonadWiki (..), Session (..), WikiError (..))
import Wiki.App.Backend.Encrypted (KeyState (..), keyStateText)
import Wiki.App.Editor.Browser (currentText, focusText, proposeEdit, trackedChanges)
import Wiki.App.Plugin (Capabilities (..), Document (..), Link, Local (..), Manifest (..), OwnPage (..), OwnPages (..), PageText (..), Personal (..), SecretField (..), Secrets (..), TaskRefusal (..), Unavailable (..), Unreached (..), linkTo)
import Wiki.App.Plugin.Capability.Assistant (AssistantCapabilities (..), Models (..))
import Wiki.App.Plugin.Host.Ref (PageRef (..))
import Wiki.App.Plugin.Host.Secrets (loadLocal, putSecret, readSecretsHere, refreshSecrets, removeSecret, saveLocal)
import Wiki.App.Route (Route (PermanentLink, UserSettings), SettingsSection (AssistantSection, PluginsSection, ProfileSection, SecuritySection), pageRoute)
import Wiki.App.View.Common (Context (..), errorMessage, findSpace, mayEdit, ownSpace, spacePathOf)
import Wiki.App.View.SecretField qualified as SecretField
import Wiki.App.View.Ticking (clicksWritten)
import Wiki.Core.Id (PageId, SpaceId, UserId)
import Wiki.Core.Notification (PageLocation (..))
import Wiki.Core.Page (Page (..), PageSummary (..))
import Wiki.Core.PageKind (PageKind)
import Wiki.Core.Slug (Slug)
import Wiki.Core.Space (Space (..), pagePath, parentOrRoot)
import Wiki.Core.User (User (..))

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
-- ("Wiki.App.Plugin"'s 'Wiki.App.Plugin.Child'): the page at this path of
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
-- start page ("Wiki.App.Plugin"'s 'OwnPages'), in a view with this context.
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
    , link = \r -> linkTo context.router r.route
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
               in PageRef {space = space.id, path, page = pid, route = pageRoute spacePath path}
         in Right OwnPage {page, ref = refOf page.id, mayEdit = mayEdit context space.id, under = [(c, refOf c.id) | c <- ps, c.parent == Just page.id]}
  Nothing -> Left Gone

-- | What a plugin of this kind may make in the reader's personal space
-- ("Wiki.App.Plugin"'s 'Personal'), in a view with this context; or, for a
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
      -- The top of the space: where a page made with no parent goes, under
      -- the space's home page ('parentOrRoot').
      tops ps = [o | x <- ps, x.parent == parentOrRoot space Nothing, x.kind == k, Right o <- [ownPageIn context k space spacePath ps x.id]]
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
-- that version with 'savePage', the page view's own save: in a plain
-- space through the guard of a plain write, in an encrypted space sealed
-- with the page's key this browser holds. A save refused because the page
-- was saved since is 'Changed' with no page. Clicks that change no box save
-- nothing, and the answer is the page as read. A save deletes the saver's
-- draft of the page: while the reader keeps one, nothing is saved, and
-- they are told to open the page (an encrypted page has no draft).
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
                -- A save deletes the reader's draft of the page: a tick is
                -- refused while they keep one, which is theirs to go on
                -- with or discard on the page.
                | otherwise ->
                    join <$> attempt (getDraft p.id) >>= \case
                      Left e -> pure (Left (NotSaved (errorMessage e)))
                      Right (Just _) -> pure (Left (NotSaved draftKept))
                      Right Nothing ->
                        attempt (savePage p.id base p.title body) <&> \case
                          Right (Right saved) -> Right (textOf saved)
                          Right (Left (Conflict _)) -> Left (Changed Nothing)
                          Right (Left e) -> Left (NotSaved (errorMessage e))
                          Left e -> Left (NotSaved (errorMessage e))
    Right (Left NotFound) -> pure (Left (Changed Nothing))
    Right (Left e) -> pure (Left (NotSaved (errorMessage e)))
    Left e -> pure (Left (NotSaved (errorMessage e)))
  where
    textOf p = PageText {id = p.id, title = p.title, body = p.body, updatedAt = p.updatedAt}
    draftKept = "The page has your unpublished draft: open the page to go on with it or discard it, then tick again."
    -- The page's parent, at the path above it, is of the kind.
    underOwnKind p = case (p.parent, initMay r.path) of
      (Just parent, Just above) ->
        attempt (getPage r.space above) <&> \case
          Right (Right q) -> q.id == parent && q.kind == kind
          _ -> False
      _ -> pure False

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
