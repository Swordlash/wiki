-- | The plugins' interface: what a plugin is, what it can give the wiki,
-- and what it may ask of the wiki (#186; decision 69 and WP5.84 of
-- docs/PLAN.md).
--
-- A plugin is a 'Manifest' and its contributions. A contribution is what
-- the plugin gives the wiki, and the host calls it: 'Diagnostics',
-- problems the editor marks in the text; an 'Agent', which works on the
-- page beside the author; a 'KindView', a kind of page and how its page
-- is shown; and 'Options', the plugin's settings. A
-- plugin's own options, which the server keeps for each user in the clear
-- (decision 69), come with the input of each of its surfaces, and a
-- surface changes them by telling the host ('SetOptions',
-- 'SaveOptions'): the host writes them, and the write goes on after the
-- surface has gone. A
-- capability is what the plugin may ask of the host: read the document
-- and propose a change to it, link to its settings, keep secrets in the
-- user's vault ('Secrets') and a cache in this browser ('Local')
-- ('Capabilities'). A
-- surface is what the plugin draws itself: for a built-in plugin, a
-- Halogen component. The small things are data that the host draws, so
-- that they look like the wiki's own: an agent's buttons
-- ('AgentButton'), and problems.
--
-- A built-in plugin is Haskell compiled into the application, a value of
-- 'Plugin' in the list of "Wiki.App.Plugin.Registry". It imports this
-- module, the capabilities under "Wiki.Plugin.Capability", its own
-- modules, wiki-core and packages that are not the wiki's; nothing else of
-- the application's inside. A test of the imports keeps that
-- (@Test.PluginImports@). An external plugin, a later package, will
-- implement the same names over messages, in a sandboxed frame.
--
-- The interface is a package of its own, wiki-plugin-api, which depends
-- of the wiki's packages on wiki-core and wiki-api alone (WP5.143 of
-- docs/PLAN.md), so that a plugin's package can depend on it without
-- depending on the application. The few definitions of the application's
-- that the interface names (the reader's clock, the state of a surface's
-- writes, the helpers for surfaces) are defined here, and the application's
-- modules that held them re-export them.
--
-- The interface changes freely while every plugin is built in. It is
-- frozen when the first external plugin ships.
module Wiki.Plugin
  ( -- * A plugin
    Plugin (..)
  , Manifest (..)
  , PluginId (..)
  , builtin
  , SecretSpec (..)

    -- * Diagnostics
  , Diagnostics (..)
  , Drawn (..)

    -- * An agent
  , Agent (..)
  , AgentQuery (..)
  , AgentOutput (..)
  , AgentInput (..)
  , Editing (..)
  , AgentButton (..)
  , Face (..)

    -- * A kind of page
  , KindView (..)
  , KindInput (..)
  , KindOutput (..)
  , WritesState (..)
  , writesAtRest
  , OptionsChange (..)
  , Child (..)
  , PageText (..)
  , PageWrite (..)
  , Target (..)
  , WriteFailure (..)
  , ReaderClock (..)
  , KindData (..)
  , ChildData (..)
  , kindData
  , childData

    -- * A section of the start page
  , StartSection (..)
  , StartInput (..)
  , StartData (..)
  , startData
  , OwnPages (..)
  , OwnPage (..)
  , Unreached (..)
  , TaskRefusal (..)
  , PageRef

    -- * Options
  , Options (..)
  , OptionsInput (..)
  , OptionsOutput (..)
  , Personal (..)

    -- * Capabilities
  , Capabilities (..)
  , Document (..)

    -- * Secrets
  , Secrets (..)
  , SecretName (..)
  , Unavailable (..)
  , SecretField (..)
  , FieldSlot
  , fieldSlot
  , FieldInput (..)
  , FieldOutput (..)
  , secretField
  , Local (..)

    -- * Links
  , Link
  , linkTo
  , LinkClick
  , linkProps
  , linkAddress
  , followLink
  , openLink

    -- * Helpers for surfaces
  , attr
  , focusElement
  , clearField
  )
where

import DOM.HTML.Indexed qualified as I
import Data.Aeson (Value)
import Data.Coerce (coerce)
import Data.Row (HasType)
import Data.Time (LocalTime, NominalDiffTime, UTCTime)
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.HTML.Properties qualified as HP
import Halogen.Router (Follow, Router)
import Halogen.Router qualified as Router
import Halogen.Subscription (Emitter)
import Protolude
import Web.DOM.Internal.Types (Element (..), HTMLElement (..))
import Web.HTML.HTMLElement qualified as HTMLElement
import Web.HTML.HTMLInputElement qualified as HTMLInputElement
import Wiki.Api.Plugins (PluginId (..))
import Wiki.Core.Assistant.Edit (Change, Decision, Edit, Refusal, Replacement)
import Wiki.Core.Assistant.Prompt (Span)
import Wiki.Core.Id (PageId, SpaceId, UserId)
import Wiki.Core.Markdown.Problems (IslandPlace, Problem)
import Wiki.Core.Markdown.Render (IslandKey)
import Wiki.Core.Page (Page, PageSummary)
import Wiki.Core.PageKind (PageKind)
import Wiki.Core.User (Login)
import Wiki.Core.Vault.Plugin (SecretName (..))
import Wiki.Plugin.Capability.Assistant (AssistantCapabilities)
import Wiki.Plugin.Internal.Ref (PageRef)

-- 'PluginId' is a plugin's name for the program, the server's type
-- ("Wiki.Api.Plugins"): short, in lower case, and the same in every
-- version of the plugin. Which plugins are on is a set of these.

-- | 'Manifest' is what the wiki knows of a plugin before it runs any of
-- it: its id, its name and description as the settings list them,
-- whether it is on for a user who made no choice ('onByDefault'), and the
-- secrets it keeps in the user's vault ('secrets'). The server keeps only
-- the users' choices and the administrator's set, so the default is the
-- manifest's.
data Manifest = Manifest
  { id :: PluginId
  , name :: Text
  , description :: Text
  , onByDefault :: Bool
  , secrets :: [SecretSpec]
  -- ^ The secrets the plugin may keep, by name. The host refuses any
  -- other name ('Secrets').
  }
  deriving stock (Eq, Show)

-- | The manifest of a plugin built into the wiki: its id, its name and its
-- description. A built-in plugin is on by default, and keeps no secrets
-- until it declares them.
builtin :: Text -> Text -> Text -> Manifest
builtin pluginId name description = Manifest {id = PluginId pluginId, name, description, onByDefault = True, secrets = []}

-- | 'SecretSpec' is a secret a plugin declares in its manifest: its name
-- ('SecretName'), and the label and description the host's field shows
-- for it ('SecretField').
data SecretSpec = SecretSpec
  { name :: SecretName
  , label :: Text
  , description :: Text
  }
  deriving stock (Eq, Show)

-- | 'Plugin' is a plugin, in the monad the application's components run
-- in: its manifest, and each contribution it makes, or 'Nothing' for one
-- it does not make.
data Plugin m = Plugin
  { manifest :: Manifest
  , diagnostics :: Maybe Diagnostics
  , agent :: Maybe (Agent m)
  , pageKind :: Maybe (KindView m)
  , start :: Maybe (StartSection m)
  , options :: Maybe (Options m)
  }

--------------------------------------------------------------------------------
-- Diagnostics

-- | 'Diagnostics' is a contribution of problems in the text being edited,
-- which the editor marks, counts and steps through with the problems it
-- finds itself. 'diagnose' is called each time the editor publishes its
-- problems: after the check that follows the typing, and each time an
-- island of the preview fails or is drawn after failing. It is pure, so
-- the problems appear and go exactly when what it reads changes.
newtype Diagnostics = Diagnostics {diagnose :: Drawn -> [Problem]}

-- | 'Drawn' is what the editor gives 'Diagnostics': the text it last
-- checked, where each island of that text that can fail is written
-- ('Wiki.Core.Markdown.Problems.checkText'), and the islands whose library
-- failed as the preview drew them, by key, with the library's message. A
-- failure may name a key the text no longer has: the preview may still
-- show an older text.
data Drawn = Drawn
  { text :: Text
  , islands :: Map IslandKey IslandPlace
  , failures :: Map IslandKey Text
  }

--------------------------------------------------------------------------------
-- An agent

-- | 'Agent' is a contribution to the editor: something that works on the
-- page beside the author, as the writing assistant does. Its 'surface' is
-- mounted with the editor and kept until the editor closes. It draws
-- nothing until its first button opens it; from then on it draws its
-- panel, which the host holds in a frame of its own beside the text and
-- hides while the agent is closed. The agent's buttons are data
-- ('Buttons'), which the host draws over the text.
newtype Agent m = Agent {surface :: H.Component AgentQuery (AgentInput m) AgentOutput m}

-- | 'AgentQuery' is what the host tells an agent: one of its buttons was
-- pressed ('AgentButton''s @key@), and whether the press opens the agent
-- ('True') or closes it. The host has closed its own menus and shown the
-- frame before it tells an opening, and hidden the frame before it tells
-- a closing.
data AgentQuery a = Press Text Bool a

-- | 'AgentOutput' is what an agent tells the host: the buttons it has now;
-- that it closed itself (its own close button, or Escape); that the author
-- accepted or rejected all of the changes it proposed; or the plugin's
-- options as they are to be kept from now on ('Nothing' clears them).
data AgentOutput
  = Buttons [AgentButton]
  | Closed
  | DecideAll Decision
  | SetOptions (Maybe Value)

-- | 'AgentInput' is what the host gives an agent each time the editor
-- renders: who is signed in, the plugin's options and why their last
-- write was refused, the page being edited once it is loaded, and the
-- capabilities.
data AgentInput m = AgentInput
  { user :: Maybe UserId
  , options :: Maybe Value
  -- ^ The plugin's options for the user: as the server keeps them, or as
  -- last set while their write is out. 'Nothing' when there are none.
  , refused :: Maybe Text
  -- ^ Why the server refused the last write of the plugin's options for
  -- the user, in the server's words; 'options' are then the server's. It
  -- stays until a later write of the options succeeds, or options are set
  -- again ('SetOptions'). 'Nothing' when the last write was not refused.
  , editing :: Maybe Editing
  , can :: Capabilities m
  }

-- | 'Editing' is the page being edited, as the editor holds it: its title
-- and text as last typed, the selection, how many of the changes an agent
-- proposed are still to decide, and what the author decided of each, by
-- the change's number. 'encrypted' says the page is in an encrypted space,
-- so that what an agent sends elsewhere leaves the browser decrypted.
-- 'document' reaches the editor's text itself, once it is in place.
data Editing = Editing
  { title :: Text
  , body :: Text
  , selection :: Maybe Span
  , pending :: Int
  , decisions :: Map Int Decision
  , encrypted :: Bool
  , document :: Maybe Document
  }

-- | 'AgentButton' is a button of an agent's, which the host draws over the
-- editor's text. 'key' names it in 'Press' and in the page's
-- @data-provider@ attribute; 'label' is its text, shown on hover;
-- 'title' and 'ariaLabel' are its tooltip and its name for screen
-- readers; 'selected' says it is the one the agent uses now, which is
-- pressed while the agent is open; 'unreachable' dims it, since what it
-- reaches cannot be reached from here.
data AgentButton = AgentButton
  { key :: Text
  , label :: Text
  , title :: Text
  , ariaLabel :: Text
  , selected :: Bool
  , unreachable :: Bool
  , face :: Face
  }
  deriving stock (Eq, Show)

-- | 'Face' is what an 'AgentButton' shows: a logo (one SVG path in a 24 by
-- 24 box, in its colour or in the text's), the wiki's speech bubble, or a
-- letter.
data Face = Logo Text (Maybe Text) | ChatGlyph | Letter Text
  deriving stock (Eq, Show)

--------------------------------------------------------------------------------
-- A kind of page

-- | 'KindView' is a contribution of a kind of page: the 'kind' a page is
-- made with, its 'label' and 'hint' among the kinds "New page" offers, and
-- the 'surface' the page view shows on a page of the kind, after the
-- page's own text. While the plugin is off, "New page" does not offer the
-- kind, and a page of the kind is shown as a document. The kind must be
-- one of "Wiki.Core.PageKind"'s @knownKinds@, which the backends take.
--
-- The surface's first render draws from its input alone, so that the page
-- the server renders ahead of the program is the page the program shows.
-- After it, the surface may read the pages under its page ('Child''s
-- @readText@): the calendar reads its days' pages once the month is drawn in
-- the browser. It reads the reader's clock its input gives, when it needs
-- the time, and has none in that first render's page. What
-- a library draws in the browser, in an element the surface holds by ref
-- (the calendar's month), comes after that first render, and the element
-- is empty in it. It is not shown on an old version of the page: what the
-- input holds is of the page as it is now.
--
-- The surface tells the host what it needs of it ('KindOutput'): an edit
-- of the plugin's options for the reader, as an agent does ('SetOptions'),
-- the calendar's "Subscribe"; and the state of the writes it asked of the
-- host ('KindInput''s @write@), the budget's expenses being added.
data KindView m = KindView
  { kind :: PageKind
  , label :: Text
  , hint :: Text
  , surface :: H.Component (Const Void) (KindInput m) KindOutput m
  }

-- | 'KindOutput' is what a kind's surface tells the page view.
--
-- 'OptionsEdit' is an edit of the plugin's options for the reader
-- ('OptionsChange').
--
-- 'Writes' is the state of the writes the surface asked of the host
-- through its input's @write@, told each time it changes ('WritesState':
-- counts of those out, waiting and refused). The page view keeps the last
-- state told while the surface stays mounted. While writes are only out
-- or waiting, a route followed away from the page waits for them, and the
-- browser asks before the tab is closed. While one refused is shown, or
-- anything else not saved is beside them, a route followed away asks
-- whether to leave and lose them, and the browser asks too.
--
-- 'WritesDropped' says that writes not made were forgotten (another
-- reader signed in): nothing is pending now, but they were not saved.
--
-- 'ListAgain' asks for the space's pages to be listed again: a write may
-- have made a page under the surface's page that the input's @under@ does
-- not hold, or the page written may be listed at an old address. The
-- shell reads the list of the space's pages again, and nothing else, and
-- the surface gets it in its next input. A list that fails changes
-- nothing.
data KindOutput
  = OptionsEdit OptionsChange
  | Writes WritesState
  | WritesDropped
  | ListAgain

-- | 'OptionsChange' is what a kind's surface tells the host: an edit of
-- the plugin's options for the reader. The edit is a function from the
-- options as the server keeps them to the options to keep ('Nothing'
-- clears them), or to why the edit cannot be made, in words for the
-- reader. When the edit's turn comes, the host reads the options from the
-- server, applies the edit to them, and writes the result, so that an edit
-- made in a tab open for long keeps what another device wrote since. One
-- write of the plugin's options is out at a time, as for an agent's and
-- the settings' ('SetOptions', 'SaveOptions'). While the edit is out, the
-- surface is given the edit applied to the options it had
-- ('KindInput''s @options@ and @writingOptions@); a refusal comes back as
-- a refused write's (@refused@).
newtype OptionsChange = ChangeOptions (Maybe Value -> Either Text (Maybe Value))

-- | 'WritesState' is the state of the writes a plugin's surface asked of
-- the host ('KindInput''s @write@), as counts, each a
-- fact of its own: the requests out ('out'), which may still be made; the
-- writes waiting their turn, not sent ('waiting'), lost if the surface
-- goes; and the writes refused, or whose answer did not arrive
-- ('refused'), which the surface shows with why and which leaving loses.
-- All 0 ('writesAtRest') when every write was made, or none was asked.
-- The page view tells the shell each change ("Wiki.App.View.Common"'s
-- @KindWrites@).
data WritesState = WritesState
  { out :: Int
  , waiting :: Int
  , refused :: Int
  }
  deriving stock (Eq, Show)

-- | No write out, none waiting, none refused: the state of a surface with
-- no write.
writesAtRest :: WritesState
writesAtRest = WritesState {out = 0, waiting = 0, refused = 0}

-- | 'ReaderClock' is the reader's clock, as the page view reads it to mark
-- a day's missed tasks ("Wiki.Core.Markdown.Day"'s @missed@): the present
-- time in the reader's time zone, and how long it is from now until a
-- moment of that time zone. The second is not the difference of the two
-- local times across a change of summer time. The browser's clock is
-- "Wiki.App.Browser"'s @readerClock@.
data ReaderClock = ReaderClock
  { readNow :: IO LocalTime
  , waitUntil :: LocalTime -> IO NominalDiffTime
  }

-- | 'KindInput' is what the page view gives a 'KindView''s surface each
-- time it renders: the page, the pages directly under it in the space's
-- order ('Child'), the host's write of a page under it, who is signed in
-- (their id, login and name), whether they administer the page's space,
-- the plugin's options for the reader
-- and why their last write was refused ('AgentInput''s @options@ and
-- @refused@), whether a write of those options is out or waits its turn,
-- whether those options are the ones the server keeps for the reader
-- (@settingsRead@), whether the reader may edit through the page (they may
-- edit its space, and the page view does not show the page read only, as
-- it does when the versions the server sent of a page of an encrypted
-- space were found wrong), the reader's
-- session (the shell's number of it: the same user signed out and in again
-- is another session), and the reader's clock ('ReaderClock', which
-- "Wiki.App.Browser" reads: the present time in the reader's time zone, and how long
-- it is until a moment of it; 'Nothing' where there is no reader: in the
-- page the server renders ahead of the program, and natively). Neither of
-- the clock's reads waits.
--
-- Two inputs are equal when their data are ('kindData'): the reads of the
-- pages under the page, the write and the clock are not compared, so an
-- input changes only when its data do.
data KindInput m = KindInput
  { page :: Page
  , under :: [Child m]
  , write :: PageWrite -> m (Either WriteFailure (Child m))
  -- ^ The host's write of a page directly under this page ('PageWrite').
  -- The answer is the page written, made or saved, as a 'Child': its
  -- summary at the new version, its link and its read. 'under' does not
  -- hold a page just made until the shell lists the space's pages again
  -- ('ListAgain'), so the surface reads such a page through this answer.
  -- A page 'under' holds is read as 'under' gives it: the answer's link
  -- is where the page was when it was written, and it may have moved
  -- since. Or the
  -- answer is why the write has no page to give ('WriteFailure'): nothing
  -- was written, or the server's answer to the create or the save did not
  -- arrive. It waits: call it in 'H.async'.
  , user :: Maybe UserId
  -- ^ The user signed in, as an account of the wiki: 'Nothing' for nobody
  -- signed in and for the server's operator, who has no account.
  , login :: Maybe Login
  -- ^ The login of that user ('user'), 'Nothing' exactly when 'user' is:
  -- what a page names them by in a mention (@\@login@).
  , displayName :: Maybe Text
  -- ^ The name pages show for that user ('user'), 'Nothing' exactly when
  -- 'user' is.
  , mayAdminister :: Bool
  -- ^ Whether the reader administers the page's space. A plugin may give
  -- such a reader more of its own controls (the budget: an expense
  -- entered for another person). The server's rules do not change: every
  -- reader who may edit the space may edit its pages ('mayEdit').
  , options :: Maybe Value
  , refused :: Maybe Text
  , writingOptions :: Bool
  -- ^ Whether a write of the plugin's options for the reader is out, or
  -- waits for another write of the plugins' to answer. While it is,
  -- 'options' are the ones last chosen.
  , settingsRead :: Bool
  -- ^ Whether this session's read of the reader's plugins has answered
  -- (the context's @settingsRead@). Before it does, or when it failed,
  -- 'options' are none, whatever the server keeps: a surface writes no
  -- options then, since they would replace the reader's own.
  , mayEdit :: Bool
  , reader :: Int
  , clock :: Maybe ReaderClock
  }

instance Eq (KindInput m) where
  a == b = kindData a == kindData b

-- | 'KindData' is a 'KindInput' without the reads of its pages, the write
-- and the clock: what two inputs are compared by, and what a surface keeps
-- of its input to tell a change.
data KindData = KindData
  { page :: Page
  , under :: [ChildData]
  , user :: Maybe UserId
  , login :: Maybe Login
  , displayName :: Maybe Text
  , mayAdminister :: Bool
  , options :: Maybe Value
  , refused :: Maybe Text
  , writingOptions :: Bool
  , settingsRead :: Bool
  , mayEdit :: Bool
  , reader :: Int
  }
  deriving stock (Eq)

-- | The data of an input. Its pattern names every field by its place, so
-- that a field added to 'KindInput' does not compile until it is either
-- compared here or said not to be.
kindData :: KindInput m -> KindData
kindData (KindInput page under _write user login displayName mayAdminister options refused writingOptions settingsRead mayEdit session _clock) = KindData {page, under = map childData under, user, login, displayName, mayAdminister, options, refused, writingOptions, settingsRead, mayEdit, reader = session}

-- | 'Child' is a page directly under the page shown, as the space's list
-- of pages holds it (in an encrypted space, with its title decrypted in
-- this browser), the link that opens it, and a read of its text.
--
-- 'readText' reads the page as the page view reads a page: its text, decrypted
-- in this browser in an encrypted space, or what to tell the reader when
-- it cannot be read. It reads the page at the place it has in the list the
-- input was made from; a page found there that is another one is refused.
-- It always asks the server, never a copy this tab kept. It waits: call it
-- in 'H.async'. A read records nothing on the server.
data Child m = Child
  { page :: PageSummary
  , link :: Link
  , readText :: m (Either Text PageText)
  }

instance Eq (Child m) where
  a == b = childData a == childData b

-- | 'ChildData' is a 'Child' without its read.
data ChildData = ChildData
  { page :: PageSummary
  , link :: Link
  }
  deriving stock (Eq)

-- | The data of a page under the page shown, by the places of its fields,
-- as 'kindData'.
childData :: Child m -> ChildData
childData (Child page target _read) = ChildData {page, link = target}

-- | 'PageText' is a page as 'Child''s @readText@ gives it: its id, its title,
-- its text and the time of its latest version.
data PageText = PageText
  { id :: PageId
  , title :: Text
  , body :: Text
  , updatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

-- | 'PageWrite' is a write a kind's surface asks of the host through its
-- input ('KindInput''s @write@): a page directly under the page the
-- surface is mounted on, made or changed. The plugin names a title, which
-- page ('Target'), and the change. It names no space, no path and no
-- parent: the host has them. So a plugin writes only a page directly
-- under a page of its own kind, and never a template. The host checks the
-- kind, the parent and the template flag when the write runs.
--
-- 'change' is given the text of the surface's page as the host reads it
-- when the write runs, then the text of the target page ('Nothing': there
-- is no such page yet). It answers the text to save, or why not, in words
-- for the reader. The host may apply it more than once, each time to a
-- fresh read: when the page was saved by someone else between its read and
-- its save. So 'change' works on the text it is given, never on a text the
-- surface read before. The budget reads its settings from the first text,
-- and appends an expense to the second.
data PageWrite = PageWrite
  { title :: Text
  -- ^ The title of the target page, trimmed by the host as a create
  -- trims it. A page made has it; for 'FirstTitled' it is the title looked
  -- for, compared with each page's title trimmed too: a page imported with
  -- blanks around its title is found. An 'Exactly' target must still have
  -- it, compared so. A title blank once trimmed is refused.
  , target :: Target
  , change :: Text -> Maybe Text -> Either Text Text
  }

-- | 'Target' is the page a 'PageWrite' changes. 'FirstTitled' is the
-- first page directly under the surface's page whose title is the
-- write's, the two compared trimmed, in the space's order, templates left
-- out; when there is none,
-- the host makes it (an add). 'Exactly' is that page and no other; when it
-- is no longer directly under the surface's page, is a template, or has
-- another title than the write's, the write is refused and nothing is
-- made (an edit).
--
-- 'ExactlyAt' is 'Exactly' bound to the version of the page the plugin
-- read (its @updatedAt@, which a read gives with the text, and which the
-- server compares at a save). When the host's read of the page in a try
-- shows another version, the write is refused with the words given,
-- nothing is saved, and no try starts again, a save answered 'Conflict'
-- included. A plugin binds a write so when equal text is not enough: a
-- budget's row deleted and an identical one added back gives the same
-- text, and a correction of "the first of two equal rows" would then
-- change the other expense.
data Target = FirstTitled | Exactly PageId | ExactlyAt PageId UTCTime Text
  deriving stock (Eq, Show)

-- | 'WriteFailure' is why the host's write of a page ('KindInput''s
-- @write@) answers no page. The two cases differ in what the caller may do
-- next.
data WriteFailure
  = -- | Nothing was written, for certain: a read failed before anything was
    -- sent, the change refused, the host refused, or the server refused the
    -- create or the save. The text says why, for the reader. The same write
    -- may be sent again.
    Refused Text
  | -- | The create or the save was sent, and its answer did not arrive: the
    -- connection dropped, the server took too long or failed, or its answer
    -- could not be read. The page may have been written. The text says what
    -- happened, for the reader. The caller must not send the same change
    -- again without looking at the page first: an add sent again appends
    -- the same row twice when the first one was written. The HTTP backend
    -- cannot tell a request that was never sent from one whose answer was
    -- lost, so every such failure of a create or a save is this one.
    Unconfirmed Text
  deriving stock (Eq, Show)

--------------------------------------------------------------------------------
-- A section of the start page

-- | 'StartSection' is a contribution to the start page: a section the
-- host shows above the start page's document, for every reader, the
-- calendar's "Today". Its first render draws from its input alone, so that
-- the page the server renders ahead of the program is the page the
-- program shows: a section with nothing to show for the reader draws
-- nothing, and one that will draw what it reads keeps a place for it.
-- After that render, once the input says the start page has settled and
-- gives a clock, the section may read the pages of its own kind
-- ('OwnPages'). It changes the plugin's options for the reader as a
-- kind's surface does ('OptionsChange').
newtype StartSection m = StartSection {surface :: H.Component (Const Void) (StartInput m) OptionsChange m}

-- | 'StartInput' is what the host gives a 'StartSection' each time the
-- start page renders: who is signed in and the shell's number of the
-- session ('KindInput''s @reader@), the plugin's options for the reader,
-- why their last write was refused, whether one is under way and whether
-- they were read ('KindInput''s), whether the start page has settled, the reader's clock
-- ('Nothing' in the page the server renders, and natively), and the reads
-- of the pages of the plugin's own kind ('OwnPages').
--
-- 'pageSettled' is true once the shell has shown the start page with what it
-- loaded. Before then the section reads nothing: a read ends the keeping of
-- what the server's page carried ("Wiki.App.Backend"'s @endPreload@), which the
-- start page's own views read from until then.
--
-- Two inputs are equal when their data are ('startData').
data StartInput m = StartInput
  { user :: Maybe UserId
  , reader :: Int
  , options :: Maybe Value
  , refused :: Maybe Text
  , writingOptions :: Bool
  , settingsRead :: Bool
  , pageSettled :: Bool
  , clock :: Maybe ReaderClock
  , own :: OwnPages m
  }

instance Eq (StartInput m) where
  a == b = startData a == startData b

-- | 'StartData' is a 'StartInput' without its clock and its reads.
data StartData = StartData
  { user :: Maybe UserId
  , reader :: Int
  , options :: Maybe Value
  , refused :: Maybe Text
  , writingOptions :: Bool
  , settingsRead :: Bool
  , pageSettled :: Bool
  }
  deriving stock (Eq, Show)

-- | The data of a start section's input, by the places of its fields, as
-- 'kindData'.
startData :: StartInput m -> StartData
startData (StartInput user session options refused writingOptions settingsRead pageSettled _clock _own) = StartData {user, reader = session, options, refused, writingOptions, settingsRead, pageSettled}

-- | 'OwnPages' is what a plugin may read of the pages of its own kind
-- ('KindView''s @kind@), for a section of the start page.
--
-- 'list' takes pages by their ids, each with the space it was last known
-- in, and answers for each: the page with the pages directly under it, each
-- with a 'PageRef'; or why it cannot be read ('Unreached'). It answers only
-- for a page of the plugin's own kind, and only the pages directly under
-- that page, which is what the plugin's 'KindView' is given when the reader
-- opens the page. A plugin that brings no kind of page reaches nothing.
-- 'readPage' reads a page handed by 'list', as 'Child''s @readText@ does.
-- 'link' is the link to such a page, and 'permanent' the link to a page's
-- permanent address, by its id, for a page that could not be listed.
--
-- 'setTasks' sets the boxes of tasks on a page handed by 'list', and
-- nothing else. What a plugin can change through it is exactly this: the
-- boxes of tasks (@[ ]@, @[x]@) on a page directly under a page of its own
-- kind, for a reader who may edit that page. It names the version of the
-- page the ticks were made on (its 'PageText''s @updatedAt@) and the
-- clicks, in the order they were made, each a task's index among the
-- page's tasks ("Wiki.Core.Markdown.Tasks") and the state given it. The host reads the page again; when it was
-- saved since that version, nothing is written and the answer is
-- 'Changed', with the page as it is now. Otherwise the host ticks the
-- tasks as the page view ticks them, the tasks under and above a task
-- following its rules, writes the boxes into the text, checked to change
-- nothing else, and saves it on that version, as the page view saves it.
-- The plugin never sends text. The answer is the page as saved, or as it
-- was when the ticks changed nothing.
--
-- 'list', 'readPage' and 'setTasks' wait: call them in 'H.async'. They
-- always ask the server, and end the keeping of what the page the server
-- rendered carried.
data OwnPages m = OwnPages
  { list :: [(PageId, Maybe SpaceId)] -> m (Map PageId (Either Unreached OwnPage))
  , readPage :: PageRef -> m (Either Text PageText)
  , setTasks :: PageRef -> UTCTime -> [(Int, Bool)] -> m (Either TaskRefusal PageText)
  , link :: PageRef -> Link
  , permanent :: PageId -> Link
  }

-- | 'TaskRefusal' is why 'OwnPages''s @setTasks@ wrote nothing: the page
-- was saved since the version the ticks were made on, with the page as it
-- is now when the host has it ('Changed'); or the save failed or was
-- refused, with why ('NotSaved').
data TaskRefusal = Changed (Maybe PageText) | NotSaved Text
  deriving stock (Eq, Show)

-- | 'OwnPage' is a page of the plugin's own kind as 'OwnPages''s @list@
-- gives it: the page, as its space lists it (in an encrypted space, its
-- title decrypted in this browser), its reference, whether the reader may
-- edit the pages under it, and the pages directly under it, in the
-- space's order, each with its reference.
data OwnPage = OwnPage
  { page :: PageSummary
  , ref :: PageRef
  , mayEdit :: Bool
  , under :: [(PageSummary, PageRef)]
  }

-- | 'Unreached' is why 'OwnPages''s @list@ could not give a page: it is
-- gone, deleted or where the reader may not see it, which the server tells
-- apart for nobody ('Gone'); it is no longer of the plugin's kind, with its
-- title ('NotOwnKind'); it is in an encrypted space that asks for a
-- passkey or the password each time it is opened, which nothing but the
-- space's own pages asks ('Gated'); it is in an encrypted space whose key this browser
-- cannot open without the reader (a space that asks each time it is
-- opened, keys locked on this device, a key not shared yet), with the
-- reason ('KeyNeeded'); or its space could not be listed, with the reason
-- ('Unlisted'), which a later list may not meet.
data Unreached = Gone | NotOwnKind Text | Gated | KeyNeeded Text | Unlisted Text
  deriving stock (Eq, Show)

--------------------------------------------------------------------------------
-- Options

-- | 'Options' is a plugin's settings: a component the settings page shows
-- in a section of its own.
newtype Options m = Options {surface :: H.Component (Const Void) (OptionsInput m) OptionsOutput m}

-- | 'OptionsInput' is what the settings page gives a plugin's options: who
-- is signed in, the plugin's options and why their last write was refused
-- ('AgentInput''s @options@ and @refused@), whether the page was adopted,
-- the capabilities; and, as a start section's input has them
-- ('StartInput'): the number of the reader's session, whether an edit of
-- the options is being written, whether the reader's settings are read,
-- whether the page has settled, the reads of the pages of the plugin's own
-- kind ('Nothing' where the host gives none), and the reader's personal
-- space: what the plugin may make there ('Personal'), or, while the space
-- is not enabled, the link to where the reader enables it.
data OptionsInput m = OptionsInput
  { user :: Maybe UserId
  , options :: Maybe Value
  , refused :: Maybe Text
  , adopted :: Bool
  -- ^ Whether the settings are shown at the address the page started at,
  -- from what the page carries: a page the server rendered asks the server
  -- nothing as the program adopts it. The secrets then show what this
  -- browser holds of them. False once the reader has gone to another
  -- address: settings shown then read the secrets from the server as they
  -- open ('Secrets''s @refresh@), since the copy this browser holds can be
  -- older than the vault.
  , can :: Capabilities m
  , reader :: Int
  , writingOptions :: Bool
  , settingsRead :: Bool
  , pageSettled :: Bool
  , own :: Maybe (OwnPages m)
  , personal :: Either Link (Personal m)
  }

-- | 'OptionsOutput' is what a plugin's settings tell the host: the
-- plugin's options as they are to be kept from now on ('Nothing' clears
-- them); or an edit of the options as the server keeps them, as a kind's
-- view asks one ('OptionsChange').
data OptionsOutput = SaveOptions (Maybe Value) | EditOptions OptionsChange

-- | 'Personal' is what a plugin may make in the reader's personal space,
-- given to its options while that space is enabled ('OptionsInput''s
-- @personal@; before, the options are given the link to where the reader
-- enables it).
--
-- 'pages' lists the pages of the plugin's own kind ('KindView''s @kind@)
-- anywhere in the reader's personal space, but templates, as 'OwnPages''s
-- @list@ gives a page. 'make' makes one page of the plugin's own kind at the top of
-- that space, with this title and this first text, and answers the ids
-- the create gave, the page's and its space's. The host chooses the kind, the space and the parent; the
-- plugin gives the title and the text only. So what a plugin can make
-- through it is exactly this: pages of its own kind, in the reader's own
-- personal space, as that reader, through the call and the checks "New
-- page" makes them with.
--
-- 'pages' and 'make' wait: call them in 'H.async'.
data Personal m = Personal
  { pages :: m (Either Text [OwnPage])
  , make :: Text -> Text -> m (Either Text (PageId, SpaceId))
  }

--------------------------------------------------------------------------------
-- Capabilities

-- | 'Capabilities' is what a plugin may ask of the host, as functions:
-- whether a browser is there to run it ('here'; a page rendered ahead of
-- the program has none); whether the page is a secure context ('secure');
-- a link to the plugin's settings ('optionsLink', a 'Link'); its secrets, in the
-- user's vault ('secrets'); its cache in this browser ('local'); and the
-- capabilities that only the writing assistant uses
-- ("Wiki.Plugin.Capability.Assistant").
--
-- The host makes the record for one plugin and one reader
-- ("Wiki.App.Plugin.Host"), and makes it again each time it renders. The
-- plugin's id and the reader are inside its functions: no function takes
-- a plugin's id, so a plugin can reach only its own secrets and its own
-- cache.
data Capabilities m = Capabilities
  { here :: m Bool
  , secure :: m Bool
  , optionsLink :: Link
  , secrets :: Secrets m
  , local :: Local m
  , assistant :: AssistantCapabilities m
  }

-- | 'Document' is the editor's text, which an agent reads and changes:
-- the text as it is now ('text'); the focus given back to it ('focus');
-- a change proposed as a tracked change with the given number, which the
-- author accepts or rejects ('propose': where it went and the numbers of
-- the changes it merged, or why it cannot be made); and the proposed
-- changes still undecided ('tracked'). Each returns at once.
data Document = Document
  { text :: IO Text
  , focus :: IO ()
  , propose :: Int -> Edit -> IO (Either Refusal (Replacement, [Int]))
  , tracked :: IO [Change]
  }

--------------------------------------------------------------------------------
-- Secrets

-- | 'Secrets' is a plugin's secrets, such as an API key: kept sealed in the
-- user's vault, which follows them to their other devices, under the names
-- the plugin's manifest declares ('SecretSpec'). Where the user has no
-- vault to keep them in (the demo, a page over plain HTTP, a user who has
-- not made one), they are kept in this browser, sealed where it can seal.
--
-- 'get' reads every secret the plugin keeps, by name, or says why it
-- cannot ('Unavailable'). 'put' keeps a value under a name, in the place of
-- the one it had; 'remove' forgets one. A name the manifest does not
-- declare is refused before anything is read. 'field' is the host's form
-- for one secret, which unlocks the vault where it is locked
-- ('secretField'). 'changes' tells each time what the secrets read as may
-- have changed: the vault unlocked or locked in this browser, a secret
-- kept or forgotten, here or in another tab; a surface that shows them
-- reads them again. It is made in place: call it with 'Halogen.liftEffect',
-- and subscribe. Each other function but 'field' waits: call it in
-- 'H.async'.
data Secrets m = Secrets
  { get :: m (Either Unavailable (Map SecretName Text))
  -- ^ As this browser holds them where it can: what a surface reads as it
  -- starts, which asks the server nothing ("Wiki.App.Plugin.Host.Secrets").
  , refresh :: m ()
  -- ^ Read them from the server, for when they are needed fresh (a
  -- request about to be made, settings that show them opened): a change
  -- since is announced, and 'changes' tells of it.
  , put :: SecretName -> Text -> m (Either Text ())
  , remove :: SecretName -> m (Either Text ())
  , field :: SecretField m
  , changes :: m (Emitter IO ())
  }

-- | 'Unavailable' is why a plugin's secrets cannot be read: the user's
-- vault is locked in this browser ('Locked': the host's field unlocks it);
-- nobody is signed in ('NoUser'); or something failed, with what to tell
-- the reader ('Failed').
data Unavailable = Locked | NoUser | Failed Text
  deriving stock (Eq, Show)

-- | 'SecretField' is the host's form for one of a plugin's secrets: its
-- label, whether it is set, a field to type a new value into, "Keep" and
-- "Forget", and the vault's unlock where the vault is locked. A value kept
-- is never shown again. The plugin puts it in its surface with
-- 'secretField'.
data SecretField m = SecretField
  { component :: H.Component (Const Void) (FieldInput m) FieldOutput m
  , reader :: (Int, Maybe UserId)
  -- ^ The reader the field's functions are made for: the session's number
  -- and the user.
  }

-- | 'FieldSlot' is the address of a 'SecretField' among a surface's
-- children: the reader it is made for, and the secret's name. A new reader
-- is a new address, so the field is made again for them, and none is kept
-- that still reads the former reader's secrets.
data FieldSlot = FieldSlot Int (Maybe UserId) SecretName
  deriving stock (Eq, Ord)

-- | The address of a field of these secrets for a secret's name.
fieldSlot :: Secrets m -> SecretName -> FieldSlot
fieldSlot s name = let (session, user) = s.field.reader in FieldSlot session user name

-- | 'FieldInput' is what a plugin gives a 'SecretField': the secret's name,
-- one the manifest declares, and a check of a value before it is kept,
-- with what to tell the reader when it fails (the assistant tries an API
-- key). The check waits; the field shows that it is checking. A check
-- that passes answers the value to keep, as the plugin makes it from the
-- text typed: the field keeps that value, so that what is kept is what was
-- checked (the assistant trims the spaces around a key, and tries the key
-- trimmed). A plugin that keeps the text as typed answers it unchanged.
--
-- 'binding' names what the check is for, when it depends on more than the
-- value: the assistant's is the service the key is tried against, its
-- provider and its address. A value is kept only if the binding is the same
-- when the check answers as when it was asked; otherwise the field keeps
-- nothing and says so. A plugin whose check depends on the value alone
-- gives an empty binding.
data FieldInput m = FieldInput
  { name :: SecretName
  , check :: Text -> m (Either Text Text)
  , binding :: Text
  }

-- | 'FieldOutput' is what a 'SecretField' tells the plugin: a value was kept
-- under the name, or the name's value was forgotten, or the field unlocked
-- the vault, so that the plugin reads its secrets again ('get'). And
-- 'KeepOver': the keep of a value typed under the name is over, kept
-- (after 'Kept') or not (the check refused it, the write failed), so that
-- a plugin that shows the check as going on shows it no more.
data FieldOutput = Kept SecretName | Removed SecretName | Unlocked | KeepOver SecretName
  deriving stock (Eq, Show)

-- | A 'SecretField' for one secret, in a surface whose children include
-- fields under the given label:
--
-- > type Slots = ("secret" .== H.Slot (Const Void) FieldOutput FieldSlot)
-- > ... secretField "secret" can.secrets FieldInput {name, check, binding = ""} FromField
secretField
  :: forall label
  ->forall action slots m
   . (HasType label (H.Slot (Const Void) FieldOutput FieldSlot) slots, KnownSymbol label)
  => Secrets m
  -> FieldInput m
  -> (FieldOutput -> action)
  -> H.ComponentHTML action slots m
secretField label s input onOutput = HH.slot label (fieldSlot s input.name) s.field.component input onOutput

-- | 'Local' is the plugin's cache in this browser, for this user: one JSON
-- value, kept in the clear, which no other device sees (the assistant's
-- lists of models). 'load' reads it, 'Nothing' when nothing is kept;
-- 'save' replaces it, or says why it could not. Both wait.
data Local m = Local
  { load :: m (Maybe Value)
  , save :: Value -> m (Either Text ())
  }

--------------------------------------------------------------------------------
-- Links

-- | 'Link' is a link to a place of the wiki that the host chose (a
-- plugin's settings, a page), which the application follows itself
-- ('linkProps', 'followLink', 'openLink', 'linkAddress'). A plugin cannot name the wiki's routes:
-- the host makes each link, and the plugin draws it and follows its
-- clicks.
--
-- A link holds the application's router and a route of it. The type of the
-- routes is hidden: the interface does not know the application's routes,
-- so that it can live in a package the application depends on. 'Typeable'
-- lets two links be compared, and 'Eq' compares their routes.
data Link = forall route. (Eq route, Typeable route) => Link (Router route) route

-- | Two links are the same when they lead to the same route: the
-- application has one router. A surface given an input equal to the one
-- it has draws nothing again. Links whose routes are of different types
-- are never the same; the application makes none.
instance Eq Link where
  Link _ a == Link _ b = Just a == cast b

-- | The link to a route of this router: for the host, which makes the
-- capabilities and the inputs.
linkTo :: (Eq route, Typeable route) => Router route -> route -> Link
linkTo = Link

-- | 'LinkClick' is a plain click on a 'Link', to follow. It keeps the
-- router of the link it was made on, since the route's type is hidden.
data LinkClick = forall route. (Typeable route) => LinkClick (Router route) (Follow route)

-- | The properties of an @\<a>@ that is a 'Link': its address, and its
-- plain click, handed to the component as an action.
linkProps :: Link -> (LinkClick -> action) -> [HP.IProp I.HTMLa action]
linkProps (Link router route) onFollow = Router.linkProps router (onFollow . LinkClick router) route

-- | The address a 'Link' points at, as 'linkProps' puts it in the
-- @href@: for a link that a library draws, in an element the surface holds
-- by ref (the calendar's month), which gives its plain click to the
-- surface ('openLink') and leaves any other to the browser.
linkAddress :: Link -> Text
linkAddress (Link router route) = Router.href router route

-- | Follow a plain click on a 'Link', through the link's router. The
-- click's own router is used when the two routers' routes are of
-- different types, which the application, with one router, never makes.
followLink :: (MonadIO m) => Link -> LinkClick -> H.HalogenM st act slots output m ()
followLink (Link router _) (LinkClick own f) = Router.follow (fromMaybe own (cast router)) f

-- | Go to the place of a 'Link', as following a click on it does, for a
-- click that was not on an @\<a>@: one inside an element a library draws,
-- which tells the surface in an event of its own (the calendar's month).
-- The router goes there in this step.
openLink :: (MonadIO m) => Link -> H.HalogenM st act slots output m ()
openLink (Link router route) = H.sync (Router.navigate router route)

--------------------------------------------------------------------------------
-- Helpers for surfaces

-- | An attribute Halogen has no property for (@role@, @aria-*@).
attr :: Text -> Text -> HH.IProp r i
attr name = HP.attr (HH.AttrName name)

-- | Give an element the focus, without scrolling to it.
focusElement :: (MonadIO m) => Element -> m ()
focusElement = liftIO . HTMLElement.focusWithoutScrolling . coerce

-- | Empty a form field the component does not control, such as a password
-- once it has been sent: what was typed in it would otherwise stay there.
clearField :: (MonadIO m) => Element -> m ()
clearField element = liftIO $ for_ (HTMLInputElement.fromElement element) (\input -> input.value_set "")
