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
--
-- = The notes window's reads of the page
--
-- The window reads the page when it opens, again when the shell's
-- revision moves, and anew when it is sent to another page or retries
-- after a failure. Each of these is a new reading, numbered. One read is
-- out at a time: a reading wanted while a read is out is read when that
-- read answers. Each read is numbered too, and its answer is shown only if
-- it was made for the reading current when it answers; otherwise it is
-- dropped, with the addresses made for it, and the current reading is
-- read. So a slow read never overwrites a later one, after a move from
-- page A to B and back to A included: the second reading of A is another
-- number than the first.
module Wiki.App.View.SpeakerNotes.Machine
  ( -- * Stepping through a deck
    Shape
  , stepsAt
  , within
  , forward
  , backward
  , goes
  , withNotesFootnotes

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
  , takesMoves
  , Model (..)
  , Event (..)
  , Effect (..)
  , initial
  , step
  )
where

import Data.Aeson (Value (..), eitherDecodeStrict, encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser, parseFail, parseMaybe)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Protolude hiding (First, Last)
import Wiki.Core.Id (SpaceId (..))
import Wiki.Core.Markdown.Ast (Block, Footnote (..), ListItem (..))
import Wiki.Core.Markdown.Ast qualified as Ast
import Wiki.Core.Slides (Deck (..), Slide (..), drawnFootnoteRefs, titleBlock)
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

-- | A deck whose slides' notes end with the footnotes they and the slide's
-- title refer to, for the notes window, which shows a slide's title and
-- notes without its body. The
-- deck places each footnote at the end of the body of the first slide that
-- refers to it, in its text or its notes ("Wiki.Core.Slides"): a footnote
-- referred to only in the notes is defined in the body, which the window
-- does not show, and one referred to on an earlier slide too is defined
-- on that slide. Here each slide's notes get a copy of the definitions
-- they refer to, wherever the deck placed them. The renderer numbers a
-- block of footnotes from its first, one by one, so the definitions are
-- cut into blocks of consecutive numbers: notes that refer to footnotes 1
-- and 3 get two blocks, and each definition keeps its number.
--
-- The definitions are found at any depth of a body ('everyBlock'): a
-- slide whose first reference comes after a pause has its footnotes in a
-- box of that step. A definition that refers to another footnote brings
-- that one's definition too, and so on, until no new one is referred to.
withNotesFootnotes :: Deck -> Deck
withNotesFootnotes deck = deck {slides = map withDefinitions deck.slides}
  where
    defined = Map.fromList [(k, f) | s <- deck.slides, Ast.Footnotes fs <- everyBlock s.body, f@(Footnote k _ _) <- fs]
    withDefinitions s = case Map.elems (Map.restrictKeys defined (cited Set.empty (drawnFootnoteRefs (map titleBlock (maybeToList s.title) <> s.notes)))) of
      [] -> s
      fs -> s {notes = s.notes <> map Ast.Footnotes (consecutive fs)}
    -- The footnotes some references lead to, through the references in
    -- their definitions too.
    cited seen = \case
      [] -> seen
      k : more
        | Set.member k seen -> cited seen more
        | otherwise -> cited (Set.insert k seen) (maybe [] (\(Footnote _ _ bs) -> drawnFootnoteRefs bs) (Map.lookup k defined) <> more)
    number (Footnote k _ _) = k
    consecutive = foldr joinRun []
    joinRun f = \case
      run@(next : _) : runs | number next == number f + 1 -> (f : run) : runs
      runs -> [f] : runs

-- | 'everyBlock' is every block of some blocks and every block inside them,
-- at any depth, each before those inside it. Every kind of block is named
-- below, with no wildcard: a new kind of block, with blocks inside it or
-- not, does not compile until it is named here.
everyBlock :: [Block] -> [Block]
everyBlock = concatMap (\b -> b : everyBlock (inside b))
  where
    inside = \case
      Ast.BlockQuote bs -> bs
      Ast.List _ items -> concat [bs | ListItem _ bs <- items]
      Ast.Div _ bs -> bs
      Ast.Alert _ _ bs -> bs
      Ast.Spoiler _ bs -> bs
      Ast.Footnotes fs -> concat [bs | Footnote _ _ bs <- fs]
      Ast.Para _ -> []
      Ast.Plain _ -> []
      Ast.Heading {} -> []
      Ast.ThematicBreak -> []
      Ast.Pause -> []
      Ast.CodeBlock {} -> []
      Ast.Mermaid _ -> []
      Ast.Tikz _ -> []
      Ast.MathBlock _ -> []
      Ast.HtmlBlock {} -> []
      Ast.Table {} -> []
      Ast.MarkerError {} -> []
      Ast.RawHtmlBlock _ -> []
      Ast.TableOfContents -> []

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
-- notes window, which is also the key a tab keeps the notes window under:
-- the wiki's own address (its front page's, with the base path it is
-- served under), the page's space's id and its path. So each page has one notes window, the
-- windows of two pages do not hear each other, and neither do those of two
-- wikis served from one origin under two base paths.
notesKey :: Text -> SpaceId -> [Slug] -> Text
notesKey wiki (SpaceId sid) path = "wiki-speaker-notes:" <> wiki <> ":" <> sid <> "/" <> T.intercalate "/" (map slugText path)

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

-- | 'takesMoves' is whether the window takes the keys that move the
-- presentation from the browser: only while it follows one, the only time
-- a 'Pressed' move is posted. Otherwise the browser keeps them, and the
-- arrows, Space, PageUp and PageDown scroll long notes.
takesMoves :: Model x -> Bool
takesMoves model = model.presenter == Following

-- | 'Model' is what a notes window knows: where the presentation was last
-- heard to be, as it said it (the window's own deck brings it within range
-- when it is drawn, so that a position heard before the page has loaded is
-- not lost), whether it is still there, and the page as read (@x@), with
-- the reads of it (the module's header says how they go).
data Model x = Model
  { at :: Maybe (Int, Int)
  , presenter :: Presenter
  , page :: Maybe x
  -- ^ The page as read for the current reading, or for the one before
  -- while it is read again; 'Nothing' while the first read of a page is
  -- out.
  , reading :: Int
  -- ^ The number of the current reading: moved on at each new one.
  , out :: Maybe (Int, Int)
  -- ^ The read out, by its number, with the reading it was made for.
  , reads :: Int
  -- ^ How many reads were made: the number of the latest.
  }
  deriving stock (Eq, Show)

-- | 'Event' is what happens to a notes window: it has joined the channel,
-- it has heard a message, its reader asked for a move (a key or a
-- button), it was sent to another page, the page is to be read again
-- (the window opened, or the shell's revision moved), the reader asked to
-- try again after a failure, or a read answered.
data Event x
  = Joined
  | Heard Message
  | Pressed Go
  | Elsewhere
  | Reread
  | Retried
  | Answered Int x
  deriving stock (Eq, Show)

-- | 'Effect' is what a notes window does. None of them waits.
data Effect
  = -- | Post a message on the channel.
    Post Message
  | -- | Read the page the window is for, now, under this number, with an
    -- owner of its own for the addresses the read makes; the answer comes
    -- back as 'Answered'.
    Fetch Int
  | -- | The read under this number is the page shown: its addresses are
    -- the ones shown, and those shown before are let go.
    Adopt Int
  | -- | The read under this number was for an earlier reading: let go of
    -- its addresses.
    Drop Int
  | -- | Scroll the notes to their top: another slide is shown, whose notes
    -- are read from their start. Another step of the same slide keeps the
    -- place the speaker scrolled to.
    ToTop
  | -- | Let go of the addresses of the page shown and of the reads out:
    -- the window shows another page. A read out still answers, under its
    -- number, and is dropped then.
    Release
  deriving stock (Eq, Show)

-- | A notes window that has heard nothing, with the page read already
-- (by a backend that answers at once), or not.
initial :: Maybe x -> Model x
initial page = Model {at = Nothing, presenter = Waiting, page, reading = 0, out = Nothing, reads = 0}

-- | The notes window's one rule. Joined, it asks where the presentation
-- is. Told where it is, it follows. Told that it closed, it says so, and
-- asks again: another presentation of the same page, in another tab, may
-- still be open, and answers. A move asked by the reader goes to the
-- presentation only while there is one to follow; the window moves when
-- the presentation says where it went, not before. Questions and commands
-- of other notes windows are not for it. Sent to another page, it forgets
-- the presentation and the page, and reads the new one; the component
-- joins the new page's channel, which 'Joined' then asks on. The reads go
-- as the module's header says.
step :: Event x -> Model x -> (Model x, [Effect])
step event m = case event of
  Joined -> (m, [Post Hello])
  Heard (At n k) -> (m {at = Just (n, k), presenter = Following}, [ToTop | maybe False ((/= n) . fst) m.at])
  Heard Closed -> (m {presenter = Gone}, [Post Hello])
  Heard Hello -> (m, [])
  Heard (Command _) -> (m, [])
  Pressed go
    | takesMoves m -> (m, [Post (Command go)])
    | otherwise -> (m, [])
  Elsewhere -> second (Release :) (want m {at = Nothing, presenter = Waiting, page = Nothing})
  Reread -> want m
  Retried -> want m {page = Nothing}
  Answered n x -> case m.out of
    Just (o, r)
      | o == n ->
          let answered = m {out = Nothing}
           in if r == m.reading
                then (answered {page = Just x}, [Adopt n])
                else second (Drop n :) (readNow answered)
    _ -> (m, [Drop n])

-- | A new reading: read now, or when the read out answers.
want :: Model x -> (Model x, [Effect])
want m
  | isJust m.out = (next, [])
  | otherwise = readNow next
  where
    next = m {reading = m.reading + 1}

-- | A read of the current reading, under a new number.
readNow :: Model x -> (Model x, [Effect])
readNow m = (m {reads = n, out = Just (n, m.reading)}, [Fetch n])
  where
    n = m.reads + 1
