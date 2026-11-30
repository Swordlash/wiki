-- | The calendar's options ("Wiki.App.Plugin.Calendar.Settings") as a
-- machine: a pure 'step' over 'Event's, which the surface runs and whose
-- 'Effect's it carries out. Nothing of Halogen is imported here, so the
-- rules are tested over any order of events and answers
-- ("Test.CalendarSettingsMachine"). The machine is polymorphic in @row@,
-- what the host's list gives for a calendar, which it only keeps.
--
-- The rules:
--
-- * The subscribed calendars are listed once the page has settled, with
--   one list out at a time; a list wanted while one is out (the
--   subscriptions changed) is asked when that one answers.
-- * A press of "Add calendar" is taken only with a personal space, a user,
--   the reader's settings read, and nothing under way: no press, no edit
--   told and not shown yet, no edit being written, no ask of the personal
--   space out. With the subscriptions at their most ('maxSubscriptions')
--   it makes nothing and says so ('tooMany'), at the press and when the
--   personal space's list answers.
-- * "Try again" lists the subscribed calendars again ('Retried').
-- * A press lists the pages of the plugin's kind at the top of the
--   personal space ('FindPersonal'). One not subscribed to is subscribed
--   to; with none, one is made ('Make'), and subscribed to. So a make
--   follows only a list of this press that showed none unsubscribed, and a
--   press can make one calendar at most. A press after a make whose answer
--   was lost finds the calendar made, and subscribes to it.
-- * The subscription is an edit the surface tells the host ('Subscribe');
--   the press waits until the input shows it (the options, their writing,
--   or the settings read changed), and then ends. A failure ends the press
--   with its line.
-- * Another reader: the press under way and the rows go in the step that
--   takes the new input; the asks out stay counted until they answer, and
--   their answers change nothing.
module Wiki.App.Plugin.Calendar.Settings.Machine
  ( -- * The model
    Model (..)
  , Input (..)
  , Press (..)
  , Stage (..)
  , Ticket (..)
  , initial
  , busy

    -- * The step
  , Event (..)
  , Effect (..)
  , step
  )
where

import Protolude
import Wiki.App.Plugin.Calendar.Options (maxSubscriptions, tooMany)
import Wiki.Core.Id (PageId, SpaceId)

-- | 'Ticket' is the number of one ask: its answer comes back with it.
newtype Ticket = Ticket Int
  deriving stock (Eq, Ord, Show)

-- | 'Input' is what the surface tells the machine of its input: the
-- reader's session, whether a user is signed in, the calendars subscribed
-- to (each with its space), whether the reader's personal space is enabled
-- ('Wiki.App.Plugin.Personal' given), whether the page has settled,
-- whether an edit of the options is being written, and whether the
-- reader's settings are read.
data Input = Input
  { reader :: Int
  , user :: Bool
  , subscribed :: [(PageId, SpaceId)]
  , personal :: Bool
  , settled :: Bool
  , writing :: Bool
  , settingsRead :: Bool
  }
  deriving stock (Eq, Show)

-- | 'Stage' is where a press is: its list of the personal space out, its
-- make out, or its subscription told and not shown yet.
data Stage = Finding Ticket | Making Ticket | Waiting
  deriving stock (Eq, Show)

-- | 'Press' is a press of "Add calendar" under way: its number and stage.
data Press = Press
  { number :: Int
  , stage :: Stage
  }
  deriving stock (Eq, Show)

-- | 'Model' is what the machine knows: the input; the subscribed
-- calendars as the last list of this reader gave them; the list out, if
-- one is, and whether its answer is still wanted; whether another list is
-- wanted; the press under way; the ask of the personal space out (a list
-- or a make), and whether its answer is still wanted; whether an
-- "Unsubscribe" was told and not shown yet; the number of the last press;
-- the failure's line; and the next ticket.
data Model row = Model
  { input :: Input
  , listed :: Maybe (Map PageId row)
  , listing :: Maybe (Ticket, Bool)
  , relist :: Bool
  , press :: Maybe Press
  , asking :: Maybe (Ticket, Bool)
  , sent :: Bool
  , presses :: Int
  , problem :: Maybe Text
  , next :: Ticket
  }
  deriving stock (Eq, Show)

-- | A machine that has read nothing.
initial :: Input -> Model row
initial input = Model {input, listed = Nothing, listing = Nothing, relist = True, press = Nothing, asking = Nothing, sent = False, presses = 0, problem = Nothing, next = Ticket 0}

data Event row
  = -- | The surface's input, as it is now.
    Inputs Input
  | -- | The reader pressed "Add calendar".
    Pressed
  | -- | The reader pressed "Unsubscribe" for this calendar.
    Unsubscribed PageId
  | -- | The reader pressed "Try again": the calendars are listed again.
    Retried
  | -- | The answer of the list of the subscribed calendars with this
    -- ticket.
    Listed Ticket (Map PageId row)
  | -- | The answer of the list of the personal space with this ticket: its
    -- calendars at the top, each with its space, or why it failed.
    Found Ticket (Either Text [(PageId, SpaceId)])
  | -- | The answer of the make with this ticket: the calendar made, with
    -- its space, or why it failed.
    Made Ticket (Either Text (PageId, SpaceId))
  deriving stock (Eq, Show)

data Effect
  = -- | List these subscribed calendars, under this ticket.
    List Ticket [(PageId, SpaceId)]
  | -- | List the calendars at the top of the personal space, under this
    -- ticket.
    FindPersonal Ticket
  | -- | Make a calendar at the top of the personal space, under this
    -- ticket.
    Make Ticket
  | -- | Tell the host the edit that subscribes to this calendar.
    Subscribe (PageId, SpaceId)
  | -- | Tell the host the edit that takes this calendar out.
    Unsubscribe PageId
  deriving stock (Eq, Show)

-- | Whether the surface takes no press, and no "Unsubscribe": something is
-- under way, or the reader's settings are not read.
busy :: Model row -> Bool
busy m = isJust m.press || isJust m.asking || m.sent || m.input.writing || not m.input.settingsRead

step :: Event row -> Model row -> (Model row, [Effect])
step event m = case event of
  Inputs input -> settle (withInput input m)
  Pressed
    | not (busy m) && m.input.personal && m.input.user && full m -> (m {problem = Just tooMany}, [])
    | not (busy m) && m.input.personal && m.input.user ->
        let (t, m1) = ticket m
            number = m.presses + 1
         in (m1 {press = Just Press {number, stage = Finding t}, asking = Just (t, True), presses = number, problem = Nothing}, [FindPersonal t])
    | otherwise -> (m, [])
  Unsubscribed p
    | not (busy m) && m.input.user -> (m {sent = True, problem = Nothing}, [Unsubscribe p])
    | otherwise -> (m, [])
  Retried -> settle m {relist = True}
  Listed t answer -> case m.listing of
    Just (t', wanted)
      | t == t' -> settle (m {listing = Nothing, listed = if wanted then Just answer else m.listed})
    _ -> (m, [])
  Found t answer -> case (m.asking, m.press) of
    (Just (t', True), Just p)
      | t == t'
      , p.stage == Finding t ->
          let freed = m {asking = Nothing}
           in case answer of
                Left why -> (freed {press = Nothing, problem = Just why}, [])
                Right tops -> case [c | c@(page, _) <- tops, page `notElem` map fst m.input.subscribed] of
                  _ | full m -> (freed {press = Nothing, problem = Just tooMany}, [])
                  c : _ -> (freed {press = Just p {stage = Waiting}}, [Subscribe c])
                  [] ->
                    let (t2, m1) = ticket freed
                     in (m1 {press = Just p {stage = Making t2}, asking = Just (t2, True)}, [Make t2])
    (Just (t', False), _) | t == t' -> (m {asking = Nothing}, [])
    _ -> (m, [])
  Made t answer -> case (m.asking, m.press) of
    (Just (t', True), Just p)
      | t == t'
      , p.stage == Making t ->
          let freed = m {asking = Nothing}
           in case answer of
                Left why -> (freed {press = Nothing, problem = Just why}, [])
                Right c -> (freed {press = Just p {stage = Waiting}}, [Subscribe c])
    (Just (t', False), _) | t == t' -> (m {asking = Nothing}, [])
    _ -> (m, [])

-- | The model with the surface's input. Another reader: the press, the
-- rows, the failure and an edit told go, the asks out are no longer
-- wanted, and the calendars are listed again. An edit told is shown, or
-- refused, by a change of the subscriptions, of their writing, or of the
-- settings read: the press waiting for it ends.
withInput :: Input -> Model row -> Model row
withInput input m
  | input.reader /= m.input.reader =
      m
        { input
        , listed = Nothing
        , listing = (\(t, _) -> (t, False)) <$> m.listing
        , relist = True
        , press = Nothing
        , asking = (\(t, _) -> (t, False)) <$> m.asking
        , sent = False
        , problem = Nothing
        }
  | otherwise =
      let moved = input.subscribed /= m.input.subscribed || input.writing /= m.input.writing || input.settingsRead /= m.input.settingsRead
       in m
            { input
            , sent = m.sent && not moved
            , press = if moved then mfilter (\p -> p.stage /= Waiting) m.press else m.press
            , relist = m.relist || input.subscribed /= m.input.subscribed
            }

-- | The model after a step, with the list it sends: once the page has
-- settled, when one is wanted and none is out.
settle :: Model row -> (Model row, [Effect])
settle m
  | m.input.settled && m.relist && isNothing m.listing =
      if null m.input.subscribed
        then (m {relist = False}, [])
        else
          let (t, m1) = ticket m
           in (m1 {listing = Just (t, True), relist = False}, [List t m.input.subscribed])
  | otherwise = (m, [])

-- | Whether the reader is subscribed to the most calendars there can be.
full :: Model row -> Bool
full m = length m.input.subscribed >= maxSubscriptions

-- | A new ticket, and the model that gives the next one.
ticket :: Model row -> (Ticket, Model row)
ticket m = let Ticket n = m.next in (m.next, m {next = Ticket (n + 1)})
