-- | A presentation as a slide deck: its Markdown, read as slides.
--
-- A page is presented when it is a presentation ("Wiki.Core.PageKind"),
-- whatever its text says; the text says how the deck is cut. Its parsed
-- blocks ("Wiki.Core.Markdown.Ast") are split into slides at each heading
-- of level one or two at the top level of the page, its openers, as
-- pandoc's slide writers split at slide level 2: a @##@ heading opens a
-- slide and is its title, and a @#@ heading opens a title slide, which a
-- theme lays out as Beamer lays out a title page or a section page. A
-- heading of level three or more is a heading on its slide, and so is a
-- heading of any level inside a list, a quotation or a box. A thematic
-- break (@---@) is a horizontal rule on its slide. What comes before the
-- first opener is a slide without a title, unless it shows nothing (a
-- page's text starts with its title line, @# Title@, so there is usually
-- nothing before it). On each slide:
--
-- * the opener is its title, removed from its body;
-- * a box with the class @notes@ (@[[!notes]]@ … @[[/notes]]@) holds the
--   speaker's notes, removed from the body and shown to the speaker only;
-- * the footnotes the slide refers to are placed at its end, rather than
--   all at the end of the last slide;
-- * the slide is shown in steps ('steps'), as pandoc's slide writers show
--   it. A pause, @[[!pause]]@ on a line of its own ('Pause') or among the
--   words of a paragraph ('InlinePause'), starts the next step: the
--   content after it is shown from that step on. A box
--   with the class @incremental@ (@[[!incremental]]@ … @[[/incremental]]@)
--   shows the items of the lists
--   in it one at a time: the first item with what comes before the list,
--   each further item in a step of its own. A slide without either is one
--   step.
--
-- A heading spoiler at the page's top level (@## [[!spoiler]] Question@)
-- is its heading and its section as written, in a deck: a section is a
-- slide, and a slide cannot hide itself. So the heading of a heading
-- spoiler of level one or two opens a slide as any such heading does,
-- and the openers inside a level-one heading spoiler's section open
-- theirs.
--
-- The deck's look is set once, at the top level of the page, by the line
-- @[[!style]]{theme=dark aspect=4:3 size=small}@ (themes: @beamer@, the
-- default, @light@ and @dark@; aspects: @16:9@, the default, and @4:3@;
-- sizes of the text: @small@, @normal@, the default, and @large@, or
-- one of Beamer's in points, @8pt@ to @14pt@ ('TextSize')), an
-- empty box of the class 'styleClass'. It shows nothing, on the page or on
-- a slide. The first one counts; the editor warns of any other, and of a
-- size it does not know ("Wiki.Core.Markdown.Problems").
--
-- One slide can have a size of its own, in the braces of its opener
-- (@## Plan {size=small}@), and so can a box on a slide
-- (@[[!div]]{size=large}@ … @[[/div]]@). A size names the same size
-- wherever it is written, not one relative to the size around it, and the
-- innermost wins: @normal@ in a box on a small slide is the normal size
-- (the @size@ of a 'Slide', and 'sizedBox'). A box takes a size in its
-- marker's braces, whatever its kind (@[[!incremental]]{size=small}@ too);
-- a spoiler, an alert and a quotation have no braces for one. Boxes in
-- the speaker's notes and in footnotes are not read ('readsSizes'). On a
-- document page none of this does anything.
--
-- Steps are counted as Beamer counts them, so that a Beamer PDF has one
-- page for each step the browser shows. Each block is shown from the step
-- of the last pause before it. The items of an incremental list take the
-- next steps in document order, nested lists' items included, and content
-- after the list without a pause is shown with the list's first item, as
-- in Beamer. A pause after such items starts the step after the last
-- item. A pause is read only where the Markdown reader reads one ('Pause'):
-- on the slide, in a box, an alert, a spoiler, a quotation and a list
-- item. A table or code is shown whole, at the step of the block it is.
--
-- A footnote at the slide's end is shown from the earliest step any of
-- its references on the slide is shown from, so that its text at the
-- foot appears with the text that refers to it ('noteSteps'). Only the
-- references the renderer draws count ('drawnFootnoteRefs'): not those in
-- an embed's text, which is plain, nor those in raw HTML the page's
-- allowlist drops. A reference in the title is shown from the first step,
-- and one in another footnote's text from that footnote's step. A
-- footnote the slide's text does not lead to (one referred to only in the
-- speaker's notes, or one of those put on the last slide) is shown from
-- the first step. The footnotes' separator is shown from the earliest
-- step of any of them. The steps are counted with the footnotes at the
-- step of the slide's last pause, as before footnotes had steps of their
-- own and as Beamer counts them. Beamer's PDF, written by pandoc, shows a
-- footnote from the overlay its reference is on too, with two
-- differences. A reference after an incremental list with no pause
-- between is shown with the list's first item here, but pandoc shows its
-- footnote from the list's last item on (inside the incremental box) or
-- from an overlay after it (outside the box, which adds a page). And
-- Beamer draws the separator on every overlay of a frame with a footnote.
--
-- A step changes nothing on a slide but what is visible: the slide's body
-- holds all of its content, and each piece shown from a later step than
-- the content around it is marked with its step ('stepMark', 'itemMark').
-- 'showingStep' turns the marks into the classes the stylesheet hides
-- with @visibility: hidden@, so content shown already does not move when
-- the next step appears.
--
-- Slides are rendered with the page's renderer, as one document split into
-- sections ('Wiki.Core.Markdown.Render.renderSections'). So a slide shows
-- everything a page does, and a formula on the fifth slide uses the macros
-- the first slide defined.
module Wiki.Core.Slides
  ( -- * Decks
    Deck (..)
  , Slide (..)
  , SlideTitle (..)
  , deckOf
  , titleBlock
  , styleClass

    -- * The page's top level, as a presentation reads it
  , deckLevel
  , isOpener
  , isLook

    -- * Steps
  , atStep
  , drawnFootnoteRefs
  , showingStep
  , stepMark
  , itemMark

    -- * Options
  , DeckOptions (..)
  , Theme (..)
  , Aspect (..)
  , TextSize (..)
  , defaultDeckOptions
  , themeName
  , aspectName
  , sizeName
  , sizeClass
  , sizePoints
  , sizeSpellings
  , readSize
  , classNormalSize
  , unknownOptions
  , sizeOf
  , unknownSize
  , readsSizes
  , openerSizes

    -- * Rendering
  , RenderedSlide (..)
  , renderDeck
  , renderDeckWithIds

    -- * Slides in the source, for the editor
  , SlideSpan (..)
  , slideSpans
  , slideSpansParsed
  , fixedSlides
  , slideAtLine
  , moveSlide
  , slideChunks
  , parserLineStarts

    -- * Whether a slide's content fits
  , Fit (..)
  , fitOf
  , fitName
  , Measures
  , measuresFor
  , measuresWith
  , fitsNow
  )
where

import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (lookup)
import Data.Sequence qualified as Seq
import Data.Text qualified as T
import Halogen.HTML qualified as HH
import Protolude
import Wiki.Core.Markdown.Ast
import Wiki.Core.Markdown.Frame (FrameScheme (..))
import Wiki.Core.Markdown.Html qualified as Html
import Wiki.Core.Markdown.Render (Options (..), inlineNodes, renderSectionsWithIds)

-- | 'Deck': a page as slides, with its display options. There is always at
-- least one slide.
data Deck = Deck
  { options :: DeckOptions
  , slides :: [Slide]
  }
  deriving stock (Eq, Show)

-- | 'Slide': its title, if it has a heading, its body, the speaker's
-- notes for it, the number of steps it is shown in, and its own size of
-- text, if its heading names one.
data Slide = Slide
  { title :: Maybe SlideTitle
  , body :: [Block]
  -- ^ Everything the slide shows, at its last step. The pieces shown from
  -- a later step are marked ('stepMark', 'itemMark'), and the pauses are
  -- gone. A box with a size has the size's class ('sizedBox').
  , notes :: [Block]
  , steps :: Int
  -- ^ How many steps the slide is shown in: at least 1.
  , size :: Maybe TextSize
  -- ^ The size the @size@ attribute of the slide's heading names
  -- (@## Plan {size=small}@), shown in place of the deck's. 'Nothing'
  -- when the heading names none, or a size this program does not know:
  -- the slide has the deck's size.
  }
  deriving stock (Eq, Show)

-- | 'SlideTitle': the heading a slide's title comes from, as written: its
-- level, its attributes (including its @id@, but not its @size@, which is
-- the slide's) and its text.
data SlideTitle = SlideTitle
  { level :: Int
  , attributes :: Attributes
  , text :: [Inline]
  }
  deriving stock (Eq, Show)

-- | 'DeckOptions': how a deck is shown: its theme, its slides' aspect
-- ratio and the size of their text.
data DeckOptions = DeckOptions
  { theme :: Theme
  , aspect :: Aspect
  , size :: TextSize
  }
  deriving stock (Eq, Show)

-- | 'Theme': the deck's look, a CSS class in the stylesheet (@slides-theme-…@).
data Theme
  = -- | Beamer's look: a title bar, and a footer with the page's title and
    -- the slide's number. The default.
    Beamer
  | -- | Dark on light, the title as a plain heading, a quiet footer.
    Light
  | -- | Light on dark, otherwise like 'Light'.
    Dark
  deriving stock (Eq, Show, Enum, Bounded)

-- | 'Aspect': a slide's aspect ratio, width to height.
data Aspect
  = -- | 16:9, a screen's ratio. The default.
    Wide
  | -- | 4:3, an older projector's ratio, and Beamer's default.
    Standard
  deriving stock (Eq, Show, Enum, Bounded)

-- | 'TextSize': the size of the text of a deck, of one slide or of a box
-- on a slide, one of the sizes of Beamer's document class in points. In
-- the browser it is a factor of every font size on a slide, or in the
-- box: that many elevenths of the normal size ('sizePoints'). In Beamer's
-- PDF the deck's is the document class's option, and a slide's or a box's
-- that class size's own @\\normalsize@ ('classNormalSize') (WP5.147 of
-- docs/PLAN.md). The names @small@, @normal@ and @large@ are 'Pt9',
-- 'Pt11' and 'Pt12' ('sizeSpellings'), so a name and its points are the
-- same size everywhere.
data TextSize
  = Pt8
  | Pt9
  | Pt10
  | -- | The size every deck had before the attribute existed, Beamer's
    -- own. The default.
    Pt11
  | Pt12
  | Pt14
  deriving stock (Eq, Ord, Show, Enum, Bounded)

defaultDeckOptions :: DeckOptions
defaultDeckOptions = DeckOptions {theme = Beamer, aspect = Wide, size = Pt11}

-- | The table of sizes: each size's points, and its class size's
-- @\\normalsize@ in the Beamer class's size files (@size8.clo@ …
-- @size14.clo@ of LaTeX and of the @extsizes@ package, which the class
-- loads for its options @8pt@ … @14pt@): the font's size and the
-- baseline's skip, in points. LaTeX's 11pt is 10.95pt and its 14pt
-- 14.4pt. Everything else of a size is made from these
-- ('sizeName', 'sizeClass', 'readSize'), and the stylesheet has a class
-- for each with the factor @sizePoints / 11@ (a test reads it).
sizePoints :: TextSize -> Int
sizePoints = fst . sizeRow

-- | A size's @\\normalsize@ in its Beamer class size ('sizePoints').
classNormalSize :: TextSize -> (Text, Text)
classNormalSize = snd . sizeRow

sizeRow :: TextSize -> (Int, (Text, Text))
sizeRow = \case
  Pt8 -> (8, ("8", "9.5"))
  Pt9 -> (9, ("9", "10.95"))
  Pt10 -> (10, ("10", "12"))
  Pt11 -> (11, ("10.95", "13.6"))
  Pt12 -> (12, ("12", "14.5"))
  Pt14 -> (14, ("14.4", "17"))

-- | The three names of sizes, each the size it stands for.
sizeWords :: [(Text, TextSize)]
sizeWords = [("small", Pt9), ("normal", Pt11), ("large", Pt12)]

-- | Every way a size is written, as the editor's warnings list them: the
-- three names, then the sizes in points.
sizeSpellings :: [Text]
sizeSpellings = map fst sizeWords <> map sizeName [minBound .. maxBound]

-- | The size a value of @size@ names, written exactly: one of the three
-- names, or a size in points (@9pt@), in lower case with nothing around
-- it.
readSize :: Text -> Maybe TextSize
readSize value = lookup value sizeWords <|> find (\s -> sizeName s == value) [minBound .. maxBound]

-- | A theme's name, as written in the @theme@ attribute and at the end of
-- the stylesheet's class.
themeName :: Theme -> Text
themeName = \case
  Beamer -> "beamer"
  Light -> "light"
  Dark -> "dark"

-- | An aspect's name, as written in the @aspect@ attribute.
aspectName :: Aspect -> Text
aspectName = \case
  Wide -> "16:9"
  Standard -> "4:3"

-- | A size in points, as written in the @size@ attribute (@9pt@) and at
-- the end of the stylesheet's class (@slides-size-9pt@).
sizeName :: TextSize -> Text
sizeName s = show (sizePoints s) <> "pt"

-- | The stylesheet's class of a size (@slides-size-9pt@): on the
-- element around a deck's slides for the deck's size, on a slide for its
-- own, and on a box for the box's ('sizedBox').
sizeClass :: TextSize -> Text
sizeClass s = "slides-size-" <> sizeName s

-- | The size the @size@ attribute of a slide's heading or of a box names,
-- written exactly ('readSize'). A slide's size is read again from pandoc's
-- reading of the heading for Beamer ("Wiki.Server.Export.Document"),
-- which reads no braces whose quoted value starts with a space: with
-- the names exactly, the two readings agree, and anything else is a size
-- the editor warns of ('unknownSize'). The deck's own size, in
-- @[[!style]]@, is read more loosely ('optionsOf'), since only the wiki's
-- reader reads it.
sizeOf :: Attributes -> Maybe TextSize
sizeOf attrs = readSize =<< attribute "size" attrs

-- | The value of the @size@ attribute, as written, when it names no size
-- ('sizeOf'): the editor warns of it, and the size around it stays.
unknownSize :: Attributes -> Maybe Text
unknownSize attrs = case attribute "size" attrs of
  Just value | isNothing (sizeOf attrs) -> Just value
  _ -> Nothing

-- | The size of each slide's heading ('sizeOf'), the slides' openers
-- ('isOpener') in the order of the page. The Beamer export gives these to
-- its frames ("Wiki.Server.Export.Document"), because pandoc's reader
-- reads a heading's braces otherwise than the wiki's: it reads
-- @{size='small'}@, and no braces that hold a quoted value starting with
-- a space.
openerSizes :: [Block] -> [Maybe TextSize]
openerSizes page = [sizeOf attrs | (_, b@(Heading _ attrs _)) <- deckLevel (map ((),) page), isOpener b]

-- | Whether the sizes of the boxes inside a block of a presentation's top
-- level ('deckLevel') are read: in every block of a slide, but not in its
-- speaker's notes (a @[[!notes]]@ at the top level, which are not on the
-- slide) nor in the footnotes. A @[[!notes]]@ at the top level with a
-- size of its own is not read either: its notes are shown at the size of
-- the notes. The slides ('deckOf'), the editor's
-- warnings ("Wiki.Core.Markdown.Problems") and the Beamer export
-- ("Wiki.Server.Export.Document") all ask this, so that they read sizes
-- in the same places.
readsSizes :: Block -> Bool
readsSizes = \case
  Div attrs _ -> not (isNotes attrs)
  Footnotes _ -> False
  _ -> True

-- | Attributes without their @size@, which is read and not shown.
withoutSize :: Attributes -> Attributes
withoutSize = filter ((/= "size") . fst)

-- | The page's blocks as a deck.
deckOf :: [Block] -> Deck
deckOf page =
  Deck
    { options = maybe defaultDeckOptions optionsOf (head [attrs | b@(Div attrs _) <- doc, isLook b])
    , slides = map cutSteps (withFootnotes notes (nonEmpty' (filter (not . emptySlide) (map slideOf (splitAtOpeners content)))))
    }
  where
    notes = concat [ns | Footnotes ns <- doc]
    content = [if readsSizes b then sizedBox b else b | b <- doc, keep b]
    keep = \case
      Footnotes _ -> False
      b -> not (isLook b)
    -- A page with nothing but breaks is still one slide, an empty one.
    nonEmpty' = \case
      [] -> [Slide Nothing [] [] 1 Nothing]
      ss -> ss
    doc = map snd (deckLevel (map ((),) page))

-- | A slide with another body, the rest of it as it is.
withBody :: [Block] -> Slide -> Slide
withBody body s = Slide {title = s.title, body, notes = s.notes, steps = s.steps, size = s.size}

-- | A block of a slide with each box in it that has a size it knows
-- ('sizeOf') given the size's class ('sizeClass'), which the stylesheet
-- sizes its content by. Any box takes one, whatever its classes: a
-- @size@ comes only from its marker's braces, since the parser drops one
-- from a line of attributes alone ("Wiki.Core.Markdown.Ast"), which
-- pandoc's reader drops whole for Beamer. The @size@ attribute itself is
-- taken off every box that has one. Boxes are found inside boxes,
-- alerts, spoilers, quotations and list items. 'deckOf' sizes the blocks
-- of the top level whose sizes are read ('readsSizes').
sizedBox :: Block -> Block
sizedBox = \case
  Div attrs bs
    | isJust (attribute "size" attrs) -> Div (withoutSize attrs <> [("class", sizeClass s) | Just s <- [sizeOf attrs]]) (map sizedBox bs)
    | otherwise -> Div attrs (map sizedBox bs)
  Alert kind title bs -> Alert kind title (map sizedBox bs)
  BlockQuote bs -> BlockQuote (map sizedBox bs)
  Spoiler h bs -> Spoiler h (map sizedBox bs)
  List kind items -> List kind [ListItem task (map sizedBox bs) | ListItem task bs <- items]
  other -> other

-- | 'deckLevel' is the page's top level as a presentation reads it: its
-- blocks, with each heading spoiler among them (not those inside a
-- quotation, a box or a list) as its heading and then its section's
-- blocks, as written ('Wiki.Core.Markdown.Ast.OnHeading'), and the
-- heading spoilers in those sections the same. Each block keeps what it
-- carries; a block of a section the parser gathered into its spoiler
-- carries the spoiler's.
--
-- This is the one place the slides' top level is decided: 'deckOf' cuts
-- the slides and reads the look from it, and the editor's warnings of a
-- presentation ("Wiki.Core.Markdown.Problems") and its list of slides
-- read the same blocks, with their own lines, from
-- 'Wiki.Core.Markdown.Ast.parseDeckSpans', whose heading spoilers have
-- no section gathered into them. An opener is a heading of level one or
-- two among these blocks ('isOpener'), and the look is the first
-- @[[!style]]@ among them ('isLook').
deckLevel :: [(a, Block)] -> [(a, Block)]
deckLevel = concatMap $ \(at, b) -> case b of
  Spoiler h bs | h.kind == OnHeading -> deckLevel [(at, x) | x <- bs]
  _ -> [(at, b)]

-- | Whether a block of 'deckLevel' is the line @[[!style]]{…}@, which sets
-- a presentation's look: the first one does.
isLook :: Block -> Bool
isLook = \case
  Div attrs [] -> isOptions attrs
  _ -> False

-- | A slide's title as the heading it was written as, for rendering.
titleBlock :: SlideTitle -> Block
titleBlock t = Heading t.level t.attributes t.text

-- | The blocks before the first opener, then each opener with the blocks
-- up to the next: the slides' blocks ('isOpener').
splitAtOpeners :: [Block] -> [[Block]]
splitAtOpeners bs = case break isOpener bs of
  (before, []) -> [before]
  (before, opener : after) -> before : go opener after
  where
    go opener rest = case break isOpener rest of
      (inside, []) -> [opener : inside]
      (inside, next : after) -> (opener : inside) : go next after

-- | Whether a block of 'deckLevel' opens a slide: a heading of level one
-- or two.
isOpener :: Block -> Bool
isOpener = \case
  Heading level _ _ -> level <= 2
  _ -> False

-- | A slide of its blocks: its opener the title, and none for the blocks
-- before the first opener. The opener's @size@ is the slide's, and not
-- the title's.
slideOf :: [Block] -> Slide
slideOf bs = Slide {title, body, notes = concat [inner | Div attrs inner <- bs, isNotes attrs], steps = 1, size}
  where
    shown = filter (not . notesDiv) bs
    (title, size, body) = case shown of
      Heading level attributes text : rest | level <= 2 -> (Just SlideTitle {level, attributes = withoutSize attributes, text}, sizeOf attributes, rest)
      _ -> (Nothing, Nothing, shown)
    notesDiv = \case
      Div attrs _ -> isNotes attrs
      _ -> False

emptySlide :: Slide -> Bool
emptySlide s = isNothing s.title && all (== Pause) s.body && null s.notes

isNotes :: Attributes -> Bool
isNotes attrs = "notes" `elem` classes attrs

isOptions :: Attributes -> Bool
isOptions attrs = styleClass `elem` classes attrs

-- | The options the attributes of @[[!style]]@ set. An option the attributes
-- leave out, or set to an unknown value, gets the default.
optionsOf :: Attributes -> DeckOptions
optionsOf attrs =
  DeckOptions
    { theme = fromMaybe defaultDeckOptions.theme (named themeName =<< attribute "theme" attrs)
    , aspect = fromMaybe defaultDeckOptions.aspect (named aspectName . T.replace "/" ":" =<< attribute "aspect" attrs)
    , size = fromMaybe defaultDeckOptions.size (deckSize =<< attribute "size" attrs)
    }

-- | The size the deck's @size@ names: one of the three names in any case,
-- with spaces around it, as the deck's size was read before sizes in
-- points existed; or a size written exactly ('readSize').
deckSize :: Text -> Maybe TextSize
deckSize value = lookup (T.toLower (T.strip value)) sizeWords <|> readSize value

-- | The value an option's attribute names, if it names one: its name
-- ('themeName', 'aspectName') in any case, with spaces around it.
named :: (Enum a, Bounded a) => (a -> Text) -> Text -> Maybe a
named name value = find (\a -> name a == T.toLower (T.strip value)) [minBound .. maxBound]

-- | The attributes of @[[!style]]@ whose value names nothing, which the
-- editor warns of: each with its key, the value as written, the names it
-- takes and the default's name, which the slides show instead. Only the
-- size is checked. A theme or an aspect this program does not know falls
-- back to the default without a word, as it did before the size existed.
-- The check reads a value as 'optionsOf' does ('deckSize'), so that the
-- warning and the slides never disagree.
unknownOptions :: Attributes -> [(Text, Text, [Text], Text)]
unknownOptions attrs =
  [ ("size", value, sizeSpellings, "normal")
  | Just value <- [attribute "size" attrs]
  , isNothing (deckSize value)
  ]

-- | Each footnote placed at the end of the first slide that refers to it,
-- and the footnotes no slide refers to at the end of the last slide.
withFootnotes :: [Footnote] -> [Slide] -> [Slide]
withFootnotes [] slides = slides
withFootnotes notes slides = case go IntSet.empty slides of
  (placed, ss) -> case unsnoc ss of
    Just (start, final) | unplaced@(_ : _) <- [n | n@(Footnote k _ _) <- notes, not (IntSet.member k placed)] -> start <> [addNotes unplaced final]
    _ -> ss
  where
    go placed = \case
      [] -> (placed, [])
      s : rest ->
        let refs = footnoteRefs (foldMap (pure . titleBlock) s.title <> s.body <> s.notes)
            here = [n | n@(Footnote k _ _) <- notes, k `elem` refs, not (IntSet.member k placed)]
            placed' = IntSet.union placed (IntSet.fromList [k | Footnote k _ _ <- here])
         in second (addNotes here s :) (go placed' rest)
    addNotes here s = if null here then s else withBody (s.body <> [Footnotes here]) s

-- | The numbers of the footnotes some blocks refer to, in order.
footnoteRefs :: [Block] -> [Int]
footnoteRefs = map fst . refsIn Written 1

-- | 'Refs' says which references to footnotes 'refsIn' counts: every
-- reference written ('Written'), or only those the renderer draws as a
-- footnote's number ('Drawn'). Raw HTML among a paragraph's words is read
-- as the renderer reads it ('inlineNodes'): a reference inside an element
-- the allowlist drops is not drawn. An embed's text is its @alt@, plain
-- text without the numbers, and a spoiler written wrongly shows its
-- marker line instead of its description: the references in either are
-- written and not drawn. A slide's footnotes are placed by the references
-- written on it ('withFootnotes'), and shown by those drawn ('shownRefs').
data Refs = Written | Drawn
  deriving stock (Eq)

-- | The footnotes the renderer draws a reference to in some blocks, in
-- order: each reference's footnote number, with the step the reference
-- is shown from ('refsIn').
shownRefs :: Int -> [Block] -> [(Int, Int)]
shownRefs = refsIn Drawn

-- | 'drawnFootnoteRefs' is the number of each reference to a footnote that
-- the renderer draws in some blocks, in order: those a slide's footnotes
-- are shown by. The footnotes' own block is left out. The HTML tests
-- hold it to the references found in the rendered HTML.
drawnFootnoteRefs :: [Block] -> [Int]
drawnFootnoteRefs = map fst . shownRefs 1

-- | The references to footnotes in some blocks, in order: each one's
-- footnote number, with the step the reference is shown from. The blocks
-- are shown from the step given. Inside them, a step's marks ('stepMark',
-- 'itemMark', a 'Marked' run) say from which later step a piece is
-- shown, so that in a slide's body cut into steps ('cutSteps') a
-- reference gets the step it ended up at. Blocks not cut into steps have
-- no marks, and all their references get the step given.
refsIn :: Refs -> Int -> [Block] -> [(Int, Int)]
refsIn which = go
  where
    go at = concatMap $ \case
      Div attrs bs | Just (_, k) <- markOf attrs -> go (max at k) bs
      Div _ bs -> go at bs
      Para xs -> inlines at xs
      Plain xs -> inlines at xs
      Heading _ _ xs -> inlines at xs
      BlockQuote bs -> go at bs
      -- An item is shown from the step of the mark at its end, if it has one.
      List _ items -> concat [go (foldr max at [k | Div attrs [] <- bs, Just (True, k) <- [markOf attrs]]) bs | ListItem _ bs <- items]
      Table _ header rows -> concatMap (inlines at) (header <> concat rows)
      Alert _ box bs -> foldMap (inlines at) box.title <> go at bs
      Spoiler h bs -> (if which == Written || isNothing h.problem then inlines at h.description else []) <> go at bs
      _ -> []
    inlines = run False
    -- A run of inlines, as the renderer reads it: with raw HTML among
    -- them, the HTML parsed with the Markdown between its tags, by the
    -- renderer's own 'inlineNodes', so that what its allowlist drops draws
    -- no reference. The flag says whether the run is a link's text.
    run inLink step xs = case inlineNodes inLink xs of
      Just nodes | which == Drawn -> concatMap (node inLink step) nodes
      _ -> concatMap (inline inLink step) xs
    node inLink step = \case
      Html.Element name _ children -> concatMap (node (inLink || name == "a") step) children
      Html.TextNode _ -> []
      Html.Content x -> inline inLink step x
    inline inLink step = \case
      FootnoteRef n _ -> [(n, step)]
      Marked attrs xs | Just (_, k) <- markOf attrs -> run inLink (max step k) xs
      Marked _ xs -> run inLink step xs
      Emph xs -> run inLink step xs
      Strong xs -> run inLink step xs
      Strikeout xs -> run inLink step xs
      Hidden xs -> run inLink step xs
      Link _ _ _ xs -> run True step xs
      -- The renderer writes an embed's text as its plain alt.
      Image _ _ _ xs | which == Written -> run inLink step xs
      _ -> []

----------------------------------------------------------------------
-- Steps

-- | 'Counter': where the cutting of a slide into steps is, in document
-- order. It mirrors Beamer's counter of pauses, so that the steps are
-- Beamer's overlays.
data Counter = Counter
  { shown :: Int
  -- ^ The step the content read now is shown from: the step of the last
  -- pause, or of the list item it is in.
  , next :: Int
  -- ^ The step the next item of an incremental list is shown from.
  , highest :: Int
  -- ^ The last step anything is shown from so far.
  }

-- | A slide cut into steps: its pauses taken out, the pieces shown from a
-- later step marked, and its steps counted. The footnotes placed at the
-- slide's end ('withFootnotes') are not cut with the rest: each is shown
-- from the earliest step of its references, which is known only once the
-- rest is cut ('noteSteps'). The steps are still counted with the
-- footnotes where they are, at the step of the slide's last pause, as
-- Beamer counts them: a pause that only footnotes follow makes a last
-- step, in which nothing new appears. The last slide can have two blocks
-- of footnotes, its own and those no slide refers to: they stay two,
-- since the renderer numbers a block's footnotes one after the other from
-- its first.
cutSteps :: Slide -> Slide
cutSteps s =
  let (body, counter) = runState cut (Counter 1 1 1)
      refs = shownRefs 1 (foldMap (pure . titleBlock) s.title) <> shownRefs 1 body
      steps = noteSteps refs (concat blocks)
   in s {body = body <> concatMap (markedNotes steps) blocks, steps = counter.highest}
  where
    blocks = [ns | Footnotes ns <- s.body, not (null ns)]
    cut = do
      body <- piecesOf False 1 (filter (\case Footnotes _ -> False; _ -> True) s.body)
      unless (null blocks) (gets (\c -> c.shown) >>= reach)
      pure body

-- | The step each footnote of a slide is shown from, by its number: the
-- smallest step among its references. A reference in the slide's title
-- or body has the step it is shown from ('shownRefs'). A reference in the
-- text of another of the slide's footnotes has the step that footnote is
-- shown from, so a footnote that refers to one that refers to another
-- passes its step on, and a cycle of footnotes ends at the smallest step
-- in it. A footnote that nothing
-- shown on the slide leads to (none of the slide's text refers to it,
-- nor to a footnote that refers to it) is shown from the first step, and
-- the footnotes it refers to with it.
noteSteps :: [(Int, Int)] -> [Footnote] -> IntMap.IntMap Int
noteSteps refs notes = foldl' (\done (at, ns) -> spread at ns done) IntMap.empty (IntMap.toAscList starts)
  where
    placed = IntSet.fromList [n | Footnote n _ _ <- notes]
    -- The footnotes of the slide each footnote's text refers to, read once.
    cites = IntMap.fromList [(n, [m | (m, _) <- shownRefs 1 bs, IntSet.member m placed]) | Footnote n _ bs <- notes]
    citedBy n = IntMap.findWithDefault [] n cites
    direct = IntMap.fromListWith min [(n, at) | (n, at) <- refs, IntSet.member n placed]
    -- The footnotes the slide's text leads to, through the footnotes too.
    reached = reach' (IntMap.keys direct) IntSet.empty
    reach' stack seen = case stack of
      [] -> seen
      n : more
        | IntSet.member n seen -> reach' more seen
        | otherwise -> reach' (citedBy n <> more) (IntSet.insert n seen)
    -- Where the steps start: the text's references, and the first step for
    -- a footnote the text does not lead to. By step, smallest first.
    starts = IntMap.fromListWith (<>) [(at, [n]) | (n, at) <- IntMap.toList direct <> [(n, 1) | n <- IntSet.toList placed, not (IntSet.member n reached)]]
    -- The footnotes are settled step by step, smallest first: a footnote
    -- gets the first step that reaches it, which is its smallest, and the
    -- footnotes its text refers to are followed once, then. So each
    -- footnote and each reference is looked at once. The cut runs again
    -- after each pause in the typing, and a long chain of footnotes must
    -- not make it slow, as finding the steps again until none changed did.
    spread at stack done = case stack of
      [] -> done
      n : more
        | IntMap.member n done -> spread at more done
        | otherwise -> spread at (citedBy n <> more) (IntMap.insert n at done)

-- | A block of a slide's footnotes, each marked with the step it is shown
-- from ('noteSteps'). The block stays one 'Footnotes' block, so that its
-- numbers and its separator are drawn as on a page. Each footnote shown
-- later than the earliest of them gets an 'itemMark' as its first block:
-- the renderer draws a footnote as a list item, and the stylesheet hides
-- an item with that mark, its number included. The mark goes first
-- because the renderer puts the link back to the reference at the end of
-- the footnote's last paragraph. The block is wrapped in a 'stepMark' of
-- the earliest step when that is later than the first, which hides the
-- separator too until then.
markedNotes :: IntMap.IntMap Int -> [Footnote] -> [Block]
markedNotes steps notes =
  let earliest = foldr min maxBound [stepOf n | Footnote n _ _ <- notes]
      marked = Footnotes [Footnote n label ([itemMark (stepOf n) | stepOf n > earliest] <> bs) | Footnote n label bs <- notes]
   in [if earliest > 1 then stepMark earliest [marked] else marked]
  where
    stepOf n = IntMap.findWithDefault 1 n steps

-- | Some blocks, shown from the step @shownFrom@ on (their box's or their list
-- item's), as pieces: each run of blocks shown from a later step is
-- wrapped in a 'stepMark'. The flag says whether the lists are
-- incremental here.
piecesOf :: Bool -> Int -> [Block] -> State Counter [Block]
piecesOf incremental shownFrom bs = do
  read' <- for bs $ \case
    Pause -> Nothing <$ modify pause
    b -> do
      at <- gets (\c -> c.shown)
      reach at
      b' <- blockSteps incremental at b
      pure (Just (at, b'))
  pure (concatMap marked (groupBy ((==) `on` fst) (catMaybes read')))
  where
    marked = \case
      run@((at, _) : _) | at > shownFrom -> [stepMark at (map snd run)]
      run -> map snd run

-- | A pause shows what follows after everything before it: one step
-- later, or after the last item of an incremental list, whichever is
-- later.
pause :: Counter -> Counter
pause c = let at = max (c.shown + 1) c.next in c {shown = at, next = at}

-- | The inlines of a paragraph shown from the step @shownFrom@ on, with
-- the pauses among them ('InlinePause'): each run of inlines shown from a
-- later step is marked ('Marked', as 'stepMark' marks blocks), and the
-- pauses are gone. The blocks after the paragraph go on from its last
-- pause, as after a pause on a line of its own.
inlineSteps :: Int -> [Inline] -> State Counter [Inline]
inlineSteps shownFrom xs = do
  read' <- for xs $ \case
    InlinePause _ _ -> Nothing <$ modify pause
    x -> do
      at <- gets (\c -> c.shown)
      reach at
      pure (Just (at, x))
  pure (concatMap marked (groupBy ((==) `on` fst) (catMaybes read')))
  where
    marked = \case
      run@((at, _) : _) | at > shownFrom -> [Marked (stepAttributes at) (map snd run)]
      run -> map snd run

-- | A block shown from a step, with the steps inside it: in a box, in an
-- alert, in a spoiler, in a quotation, and in a list's items.
blockSteps :: Bool -> Int -> Block -> State Counter Block
blockSteps incremental at = \case
  Div attrs bs -> Div attrs <$> piecesOf (incrementalIn attrs) at bs
  Alert kind title bs -> Alert kind title <$> piecesOf incremental at bs
  BlockQuote bs -> BlockQuote <$> piecesOf incremental at bs
  Spoiler h bs -> Spoiler h <$> piecesOf incremental at bs
  Para xs | any isInlinePause xs -> Para <$> inlineSteps at xs
  Plain xs | any isInlinePause xs -> Plain <$> inlineSteps at xs
  List kind items -> List kind <$> traverse item items
  other -> pure other
  where
    incrementalIn attrs
      | "incremental" `elem` classes attrs = True
      | "nonincremental" `elem` classes attrs = False
      | otherwise = incremental
    -- An item is shown from the next step in an incremental list, and
    -- otherwise from the step the list has reached. Its content is shown
    -- with it, up to a pause in it; after the item, the content goes on
    -- from where it was before, or from that pause.
    item (ListItem task bs) = do
      before <- gets (\c -> c.shown)
      itemAt <- if incremental then state (\c -> (c.next, c {next = c.next + 1})) else pure before
      modify (\c -> c {shown = itemAt})
      reach itemAt
      bs' <- piecesOf incremental itemAt bs
      modify (\c -> c {shown = if c.shown /= itemAt then c.shown else before})
      pure (ListItem task (bs' <> [itemMark itemAt | itemAt > at]))

reach :: Int -> State Counter ()
reach at = modify (\c -> c {highest = max c.highest at})

-- | The mark of blocks shown from a step: a box with the class
-- @slide-step@ and the step in @data-step@. It is rendered as a @div@
-- around them ('showingStep').
stepMark :: Int -> [Block] -> Block
stepMark at = Div (stepAttributes at)

-- | The attributes of the mark of a piece shown from a step: the class
-- @slide-step@ and the step.
stepAttributes :: Int -> Attributes
stepAttributes at = [("class", "slide-step"), ("data-step", show at)]

isInlinePause :: Inline -> Bool
isInlinePause = \case
  InlinePause _ _ -> True
  _ -> False

-- | The mark of a list item shown from a step: an empty box with the class
-- @slide-step-item@ and the step in @data-step@, last in the item. The
-- stylesheet hides the item that has it, marker and all, which a box
-- around the item's content could not do.
itemMark :: Int -> Block
itemMark at = Div [("class", "slide-step-item"), ("data-step", show at)] []

-- | Which mark a box is, and the step it shows its content from: 'True'
-- for an item's mark.
markOf :: Attributes -> Maybe (Bool, Int)
markOf attrs = do
  at <- readMaybe . T.unpack =<< attribute "data-step" attrs
  case classes attrs of
    "slide-step" : _ -> Just (False, at)
    "slide-step-item" : _ -> Just (True, at)
    _ -> Nothing

-- | A slide's body as shown at a step: what is shown from a later step is
-- left out, and the marks are taken away.
atStep :: Int -> Slide -> [Block]
atStep k s = blocks s.body
  where
    blocks = concatMap $ \case
      Div attrs bs | Just (item, at) <- markOf attrs -> if item || at > k then [] else blocks bs
      Div attrs bs -> [Div attrs (blocks bs)]
      Alert kind title bs -> [Alert kind title (blocks bs)]
      BlockQuote bs -> [BlockQuote (blocks bs)]
      Spoiler h bs -> [Spoiler h (blocks bs)]
      List kind items -> case [ListItem task (blocks bs) | ListItem task bs <- items, shown bs] of
        [] -> []
        shownItems -> [List kind shownItems]
      -- A footnote is shown, or not, as a list's item is.
      Footnotes notes -> case [Footnote n label (blocks bs) | Footnote n label bs <- notes, shown bs] of
        [] -> []
        shownNotes -> [Footnotes shownNotes]
      Para xs -> [Para (concatMap inline xs)]
      Plain xs -> [Plain (concatMap inline xs)]
      other -> [other]
    shown bs = and [at <= k | Div attrs _ <- bs, Just (True, at) <- [markOf attrs]]
    inline = \case
      Marked attrs xs | Just (_, at) <- markOf attrs -> if at > k then [] else xs
      x -> [x]

-- | A slide as presented at a step: everything in it, the pieces shown
-- from a later step given the class @slide-step-later@, which the
-- stylesheet hides. The structure does not change from step to step, only
-- the classes, so moving between steps redraws nothing.
showingStep :: Int -> Slide -> Slide
showingStep k s = withBody (map block s.body) s
  where
    block = \case
      Div attrs bs | Just (item, at) <- markOf attrs -> Div [("class", T.unwords ((if item then "slide-step-item" else "slide-step") : ["slide-step-later" | at > k])), ("data-step", show at)] (map block bs)
      Div attrs bs -> Div attrs (map block bs)
      Alert kind title bs -> Alert kind title (map block bs)
      BlockQuote bs -> BlockQuote (map block bs)
      Spoiler h bs -> Spoiler h (map block bs)
      List kind items -> List kind [ListItem task (map block bs) | ListItem task bs <- items]
      Footnotes notes -> Footnotes [Footnote n label (map block bs) | Footnote n label bs <- notes]
      Para xs -> Para (map inline xs)
      Plain xs -> Plain (map inline xs)
      other -> other
    inline = \case
      Marked attrs xs | Just (_, at) <- markOf attrs -> Marked [("class", T.unwords ("slide-step" : ["slide-step-later" | at > k])), ("data-step", show at)] xs
      x -> x

-- | 'RenderedSlide': a slide as HTML, its title (the heading), its body and
-- its notes, each placed where the slide view shows it.
data RenderedSlide w i = RenderedSlide
  { title :: [HH.HTML w i]
  , body :: [HH.HTML w i]
  , notes :: [HH.HTML w i]
  }

-- | The deck's slides as HTML, rendered as one document
-- ('renderSections'). An @html@ fence's frame on a slide is drawn in the
-- colours of the deck's theme ('slideScheme'), and one in the notes, which
-- are shown beside the slide in the page's colours, in the system's: the
-- deck is rendered once for each, and each part taken from its own. The
-- two renders are one document each, so their islands have the same keys.
renderDeck :: Options page w i -> Deck -> [RenderedSlide w i]
renderDeck = renderDeckWithIds ""

-- | 'renderDeck', every id the slides write (a heading's, a footnote's and
-- its references') and every link to a place in them starting with a
-- prefix ('Wiki.Core.Markdown.Render.renderSectionsWithIds'): a viewer of
-- a presentation in a page keeps its ids apart from the page's and from
-- another viewer's.
renderDeckWithIds :: Text -> Options page w i -> Deck -> [RenderedSlide w i]
renderDeckWithIds prefix opts deck = zipWith fromBoth (triples (render opts {frameScheme = slideScheme deck.options.theme})) (triples (render opts))
  where
    render o = renderSectionsWithIds o (map (prefix,) (concat [[foldMap (pure . titleBlock) s.title, s.body, s.notes] | s <- deck.slides]))
    fromBoth onSlide inPage = RenderedSlide {title = onSlide.title, body = onSlide.body, notes = inPage.notes}
    triples = \case
      title : body : notes : rest -> RenderedSlide {title, body, notes} : triples rest
      _ -> []

-- | The colours a slide of this theme is drawn in, whatever the system
-- prefers (the stylesheet's @.slide@): dark for the dark theme, light for
-- the others.
slideScheme :: Theme -> FrameScheme
slideScheme = \case
  Dark -> DarkScheme
  Beamer -> LightScheme
  Light -> LightScheme

----------------------------------------------------------------------
-- Slides in the source

-- | 'SlideSpan' is a slide as the editor finds it in a presentation's
-- source: its lines, from 1 and both included, as CodeMirror counts them
-- (@\\n@ alone ends a line), the level of its opener ('Nothing' for what
-- comes before the first opener), and its title's text. The last line is
-- the last that is not blank before the next slide's first.
data SlideSpan = SlideSpan
  { from :: Int
  , to :: Int
  , level :: Maybe Int
  , title :: Text
  }
  deriving stock (Eq, Show)

-- | Forcing a 'SlideSpan' forces its lines, level and title, so that the
-- editor can find the slides on a worker thread.
instance NFData SlideSpan where
  rnf sp = rnf (sp.from, sp.to, sp.level, sp.title)

-- | The slides of a presentation's source, in order, as the editor lists
-- and folds them: one for each opener among the blocks 'deckLevel' gives
-- ('isOpener'), read from 'parseDeckSpans', so that the editor's slides
-- are those 'deckOf' cuts; and, first, what comes before the first
-- opener, when 'deckOf' makes a slide of it. A setext heading's slide
-- starts at its title's first line.
--
-- The parser and CodeMirror count lines differently in a text with a
-- carriage return: for the parser a @\\r@ ends a line, with every line
-- feed right after it ('parserLineStarts'); for CodeMirror only a line
-- feed does. The parser's lines are made CodeMirror's here, so that a
-- text with @\\r\\n@ line breaks has its slides on the lines the editor
-- shows (its rows' fits, the preview following the cursor). None when
-- two slides would start on one line of CodeMirror's (a lone @\\r@
-- between them, the slide of what comes before the first opener
-- included): the editor then has no slides to mark or follow.
slideSpans :: Text -> [SlideSpan]
slideSpans source = slideSpansParsed source (either (const []) (map (first (fmap fst))) (parseDeckSpans source))

-- | 'slideSpans' of a text the caller has parsed already, as
-- 'parseDeckSpans' or 'Wiki.Core.Markdown.Ast.parseWithLinesMarkersAndDeck'
-- gives its blocks, each with its first line: one parse serves the
-- editor's check of the text and its slides.
slideSpansParsed :: Text -> [(Maybe Int, Block)] -> [SlideSpan]
slideSpansParsed source spans
  | not (and (zipWith (<) allStarts (drop 1 allStarts))) = []
  | otherwise =
      let ends = map (subtract 1) (drop 1 starts) <> [lineCount]
          preamble = [SlideSpan {from = 1, to = lastNonBlank 1 (maybe lineCount (subtract 1) (head starts)), level = Nothing, title = ""} | untitled]
       in preamble <> [SlideSpan {from = l, to = lastNonBlank l e, level = Just lvl, title} | ((l, lvl, title), e) <- zip openers ends]
  where
    -- The slide of what comes before the first opener, when 'deckOf' makes
    -- one: not of a look, footnotes or pauses alone.
    untitled = case (deckOf (map snd spans)).slides of
      s : _ -> isNothing s.title && not (null s.body && null s.notes)
      [] -> False
    -- Every slide's first line, that slide of what comes before the first
    -- opener's included: no two may be the same line of CodeMirror's.
    allStarts = [1 | untitled] <> starts
    found = [(l, lvl, plainText xs) | (Just l, Heading lvl _ xs) <- deckLevel spans, lvl <= 2]
    openers = zipWith (\l (_, lvl, title) -> (l, lvl, title)) (editorLines [l | (l, _, _) <- found]) found
    starts = [l | (l, _, _) <- openers]
    -- CodeMirror's line of each of the parser's lines given, from 1, in
    -- order: the same lines in a text without a carriage return.
    editorLines
      | T.any (== '\r') source = atLines 1 (scanl (+) 1 (map (T.count "\n") (pieces (parserLineStarts source) source)))
      | otherwise = identity
    -- The table's entries for ascending lines, walking the table once.
    atLines n table = \case
      [] -> []
      l : ls -> case drop (l - n) table of
        t : table' -> t : atLines l (t : table') ls
        [] -> l : atLines n table ls
    -- The text cut at the parser's lines' starts, one piece a line but
    -- the last, in one walk over the text.
    pieces starts' rest = case starts' of
      a : more@(b : _) -> let (piece, rest') = T.splitAt (b - a) rest in piece : pieces more rest'
      _ -> []
    -- The lines in a sequence: a slide's last line is looked up by its
    -- number, for each slide.
    sourceLines = textLines source
    lineCount = Seq.length sourceLines
    lineAt n = fromMaybe "" (Seq.lookup (n - 1) sourceLines)
    blank n = T.all isSpace (lineAt n)
    lastNonBlank start n
      | n > start && blank n = lastNonBlank start (n - 1)
      | otherwise = n

-- | How many of a presentation's first slides stay where they are when
-- slides are moved: what comes before the first opener, and the title
-- slide, a level-one opener that is the first.
fixedSlides :: [SlideSpan] -> Int
fixedSlides spans = length (takeWhile fixed (zip [0 :: Int ..] spans))
  where
    firstOpener = length (takeWhile (isNothing . (.level)) spans)
    fixed (i, sp) = isNothing sp.level || (i == firstOpener && sp.level == Just 1)

-- | The character each line of a text starts at, as the Markdown parser
-- counts lines: commonmark 0.3.1's tokenizer ends a line at a line feed,
-- and at a carriage return together with every line feed right after it
-- (it groups characters with @Data.Text.groupBy@, which compares each
-- character with the first of the group).
parserLineStarts :: Text -> [Int]
parserLineStarts = (0 :) . go 0 . T.unpack
  where
    go i = \case
      '\n' : rest -> (i + 1) : go (i + 1) rest
      '\r' : rest ->
        let feeds = length (takeWhile (== '\n') rest)
            next = i + 1 + feeds
         in next : go next (drop feeds rest)
      _ : rest -> go (i + 1) rest
      [] -> []

-- | The index of the slide a line is on, if any: the last slide that
-- starts on or before it.
slideAtLine :: [SlideSpan] -> Int -> Maybe Int
slideAtLine spans line = lastMay [i | (i, sp) <- zip [0 ..] spans, sp.from <= line]

-- | A presentation's source as its slides' chunks ('slideSpans'): the
-- text before the first slide (blank lines, when no slide starts on the
-- first line), then each slide's text from its first line up to the next
-- slide's first, the blank lines between them included. Their
-- concatenation is the text, byte for byte. A text without slides is one
-- chunk.
slideChunks :: Text -> (Text, [Text])
slideChunks source = case slideSpans source of
  [] -> (source, [])
  spans ->
    let offsets = map lineStart (map (.from) spans) <> [T.length source]
        before = T.take (fromMaybe 0 (head offsets)) source
        chunk a b = T.take (b - a) (T.drop a source)
     in (before, zipWith chunk offsets (drop 1 offsets))
  where
    -- The character the line starts at, from the lines' starts found in
    -- one walk over the text.
    starts = Seq.fromList (scanl (\at l -> at + T.length l + 1) 0 (T.splitOn "\n" source))
    lineStart n = fromMaybe 0 (Seq.lookup (min (n - 1) (Seq.length starts - 1)) starts)

-- | Move a presentation's slide, by its index in 'slideSpans', to be the
-- slide at another index: its whole text, from its first line up to the
-- next slide's, blank lines included, and nothing else, so that every
-- slide's text is the same, only in another order. The slides that stay
-- first ('fixedSlides') do not move, and none moves before them: a move
-- that would is no move. A text with no slides, or an index out of range,
-- is left as it is, and so is a text with a carriage return: the line
-- breaks a move adds are line feeds. (The editor moves rows with
-- "Wiki.Core.SlideRows", which keeps a text's own line breaks.)
--
-- Line breaks are added where the slides would otherwise run together,
-- and nowhere else. The last slide's text, which may end without one,
-- gets a line break when another slide comes after it. A slide whose
-- title is a setext heading (@Title@, then @---@) can still be read as the
-- end of the paragraph or the list above it: when the moved text does not
-- have the same slides in the new order, a blank line goes before each
-- such slide that the move put after another and that has none
-- ('joined'). When even that does not give the same slides (a last slide
-- with a fence or a box left open, which would take in the slides moved
-- after it), the move is no move.
moveSlide :: Int -> Int -> Text -> Text
moveSlide i j source
  | T.any (== '\r') source = source
  | i == j || i < fixed || j < fixed || i >= count || j >= count = source
  | sameSlides plain = plain
  | sameSlides apart = apart
  | otherwise = source
  where
    spans = slideSpans source
    count = length spans
    fixed = fixedSlides spans
    (before, chunks) = slideChunks source
    order = reorder [0 .. count - 1]
    placed = [(k, c) | k <- order, Just c <- [atMay chunks k]]
    plain = before <> joined False placed
    apart = before <> joined True placed
    -- The same slides, in the new order: each with its level, its title
    -- and its lines as they were.
    sameSlides text = map (written text) (slideSpans text) == map (written source) (reorder spans)
    written text sp = (sp.level, sp.title, take (sp.to - sp.from + 1) (drop (sp.from - 1) (T.splitOn "\n" text)))
    reorder :: [a] -> [a]
    reorder xs = case atMay xs i of
      Nothing -> xs
      Just x -> let rest = take i xs <> drop (i + 1) xs in take j rest <> [x] <> drop j rest

-- | Slides' texts, each with its index in the text before the move, one
-- after the other, each but the last ending with a line break and, when
-- asked, with a blank line before a slide whose title is a setext
-- heading, where the move put it after another slide than before
-- ('moveSlide').
joined :: Bool -> [(Int, Text)] -> Text
joined apartSetext = \case
  [] -> ""
  [(_, c)] -> c
  (k, c) : next@(k', c') : rest ->
    let ended = if "\n" `T.isSuffixOf` c then c else c <> "\n"
        moved = k' /= k + 1
        apart = if apartSetext && moved && setext c' && not (endsBlank ended) then ended <> "\n" else ended
     in apart <> joined apartSetext (next : rest)
  where
    -- A slide's text starts with its opener's first line: an ATX heading
    -- starts with a hash after at most three spaces, a setext one not.
    setext c = not ("#" `T.isPrefixOf` T.dropWhile (== ' ') (T.take 4 c))
    -- Whether a text that ends with a line break has a blank line last.
    endsBlank t = case reverse (T.splitOn "\n" t) of
      _ : lastLine : _ : _ -> T.all isSpace lastLine
      _ -> False

----------------------------------------------------------------------
-- Whether a slide's content fits

-- | 'Fit' is whether a slide's content fits on it, as the editor's
-- preview measures it on a card 1024 CSS pixels wide at the deck's aspect
-- (WP5.97 of docs/PLAN.md): the smallest size a deck is promised to be
-- shown at, where what is sized in pixels (an image's width, a frame's
-- height) takes the largest share of the slide.
data Fit
  = -- | Not measured yet, or measured for a text that has changed since:
    -- never taken for 'Fits'.
    Unmeasured
  | -- | Half a line or more to spare.
    Fits
  | -- | Less than half a line to spare, or up to one line cut: it may be
    -- cut slightly.
    Tight
  | -- | More than a line cut.
    Overflowing
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The fit of a slide from what the preview measured on its body: how far
-- the bottom of its content is below the bottom of the body's room, and
-- how far its content is wider than the body, both in lines of the body's
-- text (negative when there is room to spare). The room goes down to the
-- bottom of the body's padding: the body shows what runs into its padding
-- and cuts what runs out of it, so that edge is where a slide is cut, and
-- the half line a slide that fits has to spare is counted from it.
fitOf :: Double -> Double -> Fit
fitOf below wider
  | below > 1 || wider > 1 = Overflowing
  | below > -0.5 || wider > 0 = Tight
  | otherwise = Fits

-- | A fit's name, as the editor's marks and the preview's classes write
-- it.
fitName :: Fit -> Text
fitName = \case
  Unmeasured -> "unmeasured"
  Fits -> "fits"
  Tight -> "tight"
  Overflowing -> "overflowing"

-- | 'Measures' is whether each slide of a presentation fits, as the
-- preview measured it for a text, kept with what each fit depends on in
-- that text: the slide's own lines, and the lines that set the deck's
-- look (@[[!style]]@), which set the shape and the type of every slide.
data Measures = Measures
  { look :: [Text]
  , measured :: [([Text], Fit)]
  }
  deriving stock (Eq, Show)

-- | The measures of a text: the fits by the slides' places in the deck.
-- The text is parsed for its slides; 'measuresWith' takes slides the
-- caller has.
measuresFor :: Text -> [Fit] -> Measures
measuresFor text = measuresWith text (slideSpans text)

-- | 'measuresFor' of a text whose slides ('slideSpans') the caller has
-- already, as the editor's check reads them: the text is not parsed again.
measuresWith :: Text -> [SlideSpan] -> [Fit] -> Measures
measuresWith text spans fits =
  let ls = textLines text
   in Measures
        { look = lookLines ls
        , measured = zip (slidesLines ls spans) (fits <> repeat Unmeasured)
        }

-- | Whether each slide of a text (its 'slideSpans') fits, as far as the
-- measures say: a slide's fit holds while its lines and the look are
-- those it was measured with, at the same place in the deck; a slide
-- changed since, or not measured, is 'Unmeasured'.
fitsNow :: Maybe Measures -> Text -> [SlideSpan] -> [Fit]
fitsNow measures text spans = case measures of
  Just m | m.look == lookLines ls -> zipWith current (map Just m.measured <> repeat Nothing) (zip spans (slidesLines ls spans))
  _ -> map (const Unmeasured) spans
  where
    ls = textLines text
    current found (_, written) = case found of
      Just (was, fit) | was == written -> fit
      _ -> Unmeasured

-- | A text's lines, split once, for the slides' lines to be taken from
-- ('slidesLines'). Splitting the whole text for each slide made the
-- measures cost the slides times the text: 60 splits of 285,000
-- characters on a deck of 60 slides (WP5.108 of docs/PLAN.md).
textLines :: Text -> Seq Text
textLines = Seq.fromList . T.splitOn "\n"

-- | The lines of a text that set a deck's look.
lookLines :: Seq Text -> [Text]
lookLines = filter ("[[!style]]" `T.isPrefixOf`) . map T.stripStart . toList

-- | Each slide's lines, from a text's lines ('textLines').
slidesLines :: Seq Text -> [SlideSpan] -> [[Text]]
slidesLines ls = map (\sp -> toList (Seq.take (sp.to - sp.from + 1) (Seq.drop (sp.from - 1) ls)))
