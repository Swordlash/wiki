-- | The rules of the speaker's notes in a window of their own (WP5.150 of
-- docs/PLAN.md): how a presentation ("Wiki.App.View.Slides") steps
-- through its deck, the messages it and its notes window
-- ("Wiki.App.View.SpeakerNotes") pass on the browser's channel between
-- them, and the notes window's 'Model', which 'step' alone changes. Pure:
-- nothing here imports Halogen.
--
-- = The messages
--
-- Each window reads the page itself, with the reader's rights and, in an
-- encrypted space, the reader's key. Only numbers and commands pass between
-- them, never the page's text or notes. A message is a small JSON object
-- with a version, @v@, and a kind, @t@:
--
-- * @{"v":1,"t":"hello"}@: a notes window has opened, and asks where the
--   presentation is.
-- * @{"v":1,"t":"at","slide":3,"step":2}@: the presentation shows this
--   slide at this step, each counted from 1. Posted after each move, after
--   the page is loaded, and in answer to a hello.
-- * @{"v":1,"t":"closed"}@: the presentation has closed, or left the page.
-- * @{"v":1,"t":"go","to":"next"}@: a notes window asks the presentation
--   to move, as its own keys move it: @next@, @previous@, @first@ or
--   @last@.
--
-- A message comes from another tab of the same origin, which may run an
-- older or a newer version of the program. So it is read strictly
-- ('decodeMessage'): anything that is not exactly one of these, a version
-- other than 1 included, is ignored. A newer version of the program that
-- changes a message's meaning gives it another @v@.
module Wiki.App.View.SpeakerNotes.Machine
  ( -- * Stepping through a deck
    Shape
  , stepsAt
  , within
  , forward
  , backward
  , goes

    -- * The messages
  , Go (..)
  , Message (..)
  , encodeMessage
  , decodeMessage
  , notesKey

    -- * The presentation's side
  , Asked (..)
  , presentationHears
  , announce

    -- * The notes window
  , Presenter (..)
  , Model (..)
  , Event (..)
  , Effect (..)
  , initial
  , step
  )
where

import Data.Aeson (Value (..), eitherDecodeStrict, encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser, parseFail, parseMaybe)
import Data.Text qualified as T
import Protolude hiding (First, Last)
import Wiki.Core.Id (SpaceId (..))
import Wiki.Core.Slug (Slug, slugText)

-- | 'Shape' is a deck as stepping sees it: how many steps each slide has,
-- in the deck's order. A deck not loaded yet is the empty list, which
-- steps as one slide of one step.
type Shape = [Int]

-- | How many steps a slide has, by its number counted from 1: 1 for a
-- slide the deck does not have.
stepsAt :: Shape -> Int -> Int
stepsAt shape n = max 1 (fromMaybe 1 (atMay shape (n - 1)))

-- | How many slides the deck has: at least 1.
slideCount :: Shape -> Int
slideCount = max 1 . length

-- | A slide and a step brought within the deck's range and the slide's.
within :: Shape -> (Int, Int) -> (Int, Int)
within shape (n, k) = (n', max 1 (min (stepsAt shape n') k))
  where
    n' = max 1 (min (slideCount shape) n)

-- | Where the next key goes: the next step, or else the next slide's
-- first; at the last slide's last step, nowhere.
forward :: Shape -> (Int, Int) -> (Int, Int)
forward shape (n, k)
  | k < stepsAt shape n = (n, k + 1)
  | n < slideCount shape = (n + 1, 1)
  | otherwise = (n, k)

-- | Where the previous key goes: the step before, or else the slide
-- before, whole; at the first slide's first step, nowhere.
backward :: Shape -> (Int, Int) -> (Int, Int)
backward shape (n, k)
  | k > 1 = (n, k - 1)
  | n > 1 = (n - 1, stepsAt shape (n - 1))
  | otherwise = (n, k)

-- | Where a command goes from a slide and a step: the presentation's own
-- rule for its keys, for a command from its keys or from a notes window.
goes :: Go -> Shape -> (Int, Int) -> (Int, Int)
goes = \case
  Next -> forward
  Previous -> backward
  First -> \_ _ -> (1, 1)
  Last -> \shape _ -> let n = slideCount shape in (n, stepsAt shape n)

-- | 'Go' is a move a notes window asks the presentation for.
data Go = Next | Previous | First | Last
  deriving stock (Eq, Show, Enum, Bounded)

-- | 'Message' is a message on the channel between a presentation and its
-- notes window (the module's header says what each one means).
data Message
  = Hello
  | At Int Int
  | Closed
  | Command Go
  deriving stock (Eq, Show)

-- | A message as the JSON text posted on the channel.
encodeMessage :: Message -> Text
encodeMessage message = decodeUtf8 (toS (encode (object (("v" .= (1 :: Int)) : fields))))
  where
    fields = case message of
      Hello -> ["t" .= ("hello" :: Text)]
      At n k -> ["t" .= ("at" :: Text), "slide" .= n, "step" .= k]
      Closed -> ["t" .= ("closed" :: Text)]
      Command go -> ["t" .= ("go" :: Text), "to" .= goName go]

-- | A message read from the channel: 'Nothing' for anything that is not
-- exactly a message of version 1, which is ignored. A slide and a step are
-- whole numbers from 1; fields a message does not have are ignored, so
-- that a later version may add some without a new @v@.
decodeMessage :: Text -> Maybe Message
decodeMessage raw = case eitherDecodeStrict (encodeUtf8 raw) of
  Right value -> parseMaybe parser value
  Left _ -> Nothing
  where
    parser :: Value -> Parser Message
    parser = withObject "message" $ \o -> do
      version <- o .: "v"
      unless (version == Number 1) (parseFail "another version")
      kind <- o .: "t"
      case kind :: Text of
        "hello" -> pure Hello
        "at" -> At <$> (counted =<< o .: "slide") <*> (counted =<< o .: "step")
        "closed" -> pure Closed
        "go" -> o .: "to" >>= \name -> maybe (parseFail "no such move") (pure . Command) (find ((== name) . goName) [minBound .. maxBound])
        _ -> parseFail "no such message"
    counted :: Int -> Parser Int
    counted n = if n >= 1 then pure n else parseFail "not counted from 1"

goName :: Go -> Text
goName = \case
  Next -> "next"
  Previous -> "previous"
  First -> "first"
  Last -> "last"

-- | The name of the channel between the presentations of a page and its
-- notes window, which is also the notes window's own name: the page's
-- space's id and its path. So each page has one notes window, and the
-- windows of two pages do not hear each other.
notesKey :: SpaceId -> [Slug] -> Text
notesKey (SpaceId sid) path = "wiki-speaker-notes/" <> sid <> "/" <> T.intercalate "/" (map slugText path)

-- | 'Asked' is what a notes window asks of a presentation.
data Asked
  = -- | Where it is: a notes window has just opened.
    WhereAreYou
  | -- | A move, as the presentation's own key for it moves it.
    Move Go
  deriving stock (Eq, Show)

-- | What a presentation hears in a message: a notes window's question or
-- command. Messages of other presentations of the same page are not for
-- it.
presentationHears :: Message -> Maybe Asked
presentationHears = \case
  Hello -> Just WhereAreYou
  Command go -> Just (Move go)
  At {} -> Nothing
  Closed -> Nothing

-- | What a presentation posts once it shows a slide at a step, given
-- where it last said it was: where it is now, unless it said that
-- already.
announce :: Maybe (Int, Int) -> (Int, Int) -> Maybe Message
announce said now
  | said == Just now = Nothing
  | otherwise = Just (uncurry At now)

-- | 'Presenter' is what a notes window knows of the presentation it
-- follows.
data Presenter
  = -- | Nothing heard yet: the window asked, and no presentation of the
    -- page has answered.
    Waiting
  | -- | A presentation has said where it is, and the window follows it.
    Following
  | -- | The presentation has closed, or left the page. The window keeps
    -- the notes it showed last.
    Gone
  deriving stock (Eq, Show)

-- | 'Model' is what a notes window knows of the presentation: where it
-- was last heard to be, as it said it (the window's own deck brings it
-- within range when it is drawn, so that a position heard before the page
-- has loaded is not lost), and whether it is still there.
data Model = Model
  { at :: Maybe (Int, Int)
  , presenter :: Presenter
  }
  deriving stock (Eq, Show)

-- | 'Event' is what happens to a notes window: it has joined the channel,
-- it has heard a message, or its reader asked for a move (a key or a
-- button).
data Event
  = Joined
  | Heard Message
  | Pressed Go
  deriving stock (Eq, Show)

-- | 'Effect' is what a notes window does: post a message on the channel.
newtype Effect = Post Message
  deriving stock (Eq, Show)

-- | A notes window that has heard nothing.
initial :: Model
initial = Model {at = Nothing, presenter = Waiting}

-- | The notes window's one rule. Joined, it asks where the presentation
-- is. Told where it is, it follows. Told that it closed, it says so, and
-- asks again: another presentation of the same page, in another tab, may
-- still be open, and answers. A move asked by the reader goes to the
-- presentation only while there is one to follow; the window moves when
-- the presentation says where it went, not before. Questions and commands
-- of other notes windows are not for it.
step :: Event -> Model -> (Model, [Effect])
step event m = case event of
  Joined -> (m, [Post Hello])
  Heard (At n k) -> (m {at = Just (n, k), presenter = Following}, [])
  Heard Closed -> (m {presenter = Gone}, [Post Hello])
  Heard Hello -> (m, [])
  Heard (Command _) -> (m, [])
  Pressed go
    | m.presenter == Following -> (m, [Post (Command go)])
    | otherwise -> (m, [])
