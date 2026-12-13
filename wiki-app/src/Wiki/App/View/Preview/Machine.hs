-- | The preview's lookup of the people its draft mentions (@\@login@), as a
-- machine (decision 82 in docs/PLAN.md): a pure 'step' that the preview
-- ("Wiki.App.View.Preview") runs in one @state@ call, carrying out the
-- effects it returns.
--
-- A lookup has two asks, and one of them is out at a time:
--
-- 1. The check ('Check', "Wiki.App.View.Body"'s @checkPeople@): every
--    step of a lookup but the send of the logins themselves. It may ask
--    the server whether the page is plain now (@plainNow@), which waits.
-- 2. The send ('Send', @sendPeople@): the logins a check found sendable,
--    sent to the server's lookup by login (@mentionable@).
--
-- Both are asked under a 'Scope': the page the text is of, the space's
-- record, the reader and the session. A new scope gives the machine a new
-- ticket, and what it knew of the people starts again from nothing: a
-- login nobody was found for, for an anonymous reader or among an
-- encrypted space's readers, may be found under another scope. An answer
-- is taken only under the ticket it was asked under. A check that answers
-- under another ticket sends nothing: the logins of a draft reach the
-- server only while the scope the check said yes under still holds, so a
-- sign-out, another reader, or another page while the check is out drops
-- the send.
--
-- A draft that comes while an ask is out asks nothing at once: what is
-- still lacking is asked when that ask's lookup ends, failed or not. A
-- lookup that failed with no draft since asks nothing more, so a preview
-- offline does not ask again and again; the next draft asks again.
module Wiki.App.View.Preview.Machine
  ( Scope (..)
  , sameScope
  , waitsForPage
  , Model (..)
  , Out (..)
  , initial
  , Event (..)
  , Effect (..)
  , step
  , lacking
  , mayStillSend
  )
where

import Data.Set qualified as Set
import Protolude
import Wiki.App.View.People (Checked (..), Looked (..), People (..), learned, noPeople)
import Wiki.Core.Id (PageId, UserId)
import Wiki.Core.Space (Space (encryption, id))
import Wiki.Core.Version (Author)

-- | 'Scope' is what a lookup of people depends on besides its logins: the
-- page the text is of ('Nothing' while it is not known), the space's
-- record, the reader signed in ('Nothing' for nobody), and the session's
-- number, which moves on at every sign-in and sign-out ("Wiki.App.View.Common"'s
-- @sessionNumber@), so that a reader who signs out and back in to the
-- same account is in another scope.
data Scope = Scope
  { page :: Maybe PageId
  , space :: Space
  , reader :: Maybe UserId
  , session :: Int
  }
  deriving stock (Eq, Show)

-- | Whether two scopes are the same for a lookup: the same page, the same
-- space in the same state of encryption, the same reader in the same
-- session. Another name or description of the space is the same scope.
sameScope :: Scope -> Scope -> Bool
sameScope a b =
  a.page == b.page
    && a.space.id == b.space.id
    && a.space.encryption == b.space.encryption
    && a.reader == b.reader
    && a.session == b.session

-- | Whether the people of a text wait for its page: with no page known in
-- a space the record says is plain, nothing is asked, and nothing is
-- marked asked. The logins are looked up once the page is known.
waitsForPage :: Scope -> Bool
waitsForPage s = isNothing s.page && isNothing s.space.encryption

-- | The machine's model.
data Model = Model
  { scope :: Scope
  -- ^ The scope of the input shown.
  , ticket :: Int
  -- ^ The number of the scope: it moves on in the step that takes an
  -- input under another scope. An answer is taken only under the number
  -- it was asked under, so an answer asked before a change of the scope
  -- and back is not taken.
  , mentioned :: Set Text
  -- ^ The logins the draft shown mentions.
  , known :: People
  -- ^ The people the draft mentions, as far as they have been looked up
  -- under the scope's number.
  , out :: Maybe Out
  -- ^ The ask out now, if one is: one at a time.
  }
  deriving stock (Eq, Show)

-- | 'Out' is the ask out now: under which ticket, for which logins,
-- whether it is the check or the send, and whether a draft came while it
-- was out.
data Out = Out
  { ticket :: Int
  , logins :: [Text]
  , sending :: Bool
  , again :: Bool
  }
  deriving stock (Eq, Show)

-- | The model of a preview mounted under this scope, for a draft that
-- mentions these logins, with what a first lookup answered at once, if
-- one did (over HTTP, from the people the page carries). Nothing is out:
-- the first 'Took' asks what is lacking.
initial :: Scope -> Set Text -> Maybe Looked -> Model
initial scope mentioned atFirst =
  Model
    { scope
    , ticket = 0
    , mentioned
    , known = maybe noPeople (\l -> learned (Set.toList mentioned) l noPeople) atFirst
    , out = Nothing
    }

-- | What happens to the lookup.
data Event
  = -- | The preview takes a draft (also the first one, when it starts):
    -- its scope, and the logins it mentions.
    Took Scope (Set Text)
  | -- | A check asked under this ticket, for these logins, answered.
    Checked Int [Text] Checked
  | -- | A send asked under this ticket answered. The lookup it ends is
    -- the check's batch: the logins the check knew, found or nobody, and
    -- those it sent.
    Sent Int Looked
  deriving stock (Eq, Show)

-- | What the preview carries out.
data Effect
  = -- | Check these logins under this scope; the answer comes back as
    -- 'Checked' with this ticket.
    Check Int Scope [Text]
  | -- | Send these logins under this scope, for the user the check found
    -- signed in, with the users the check knew already; the answer comes
    -- back as 'Sent' with this ticket.
    Send Int Scope UserId (Map Text Author) [Text]
  deriving stock (Eq, Show)

-- | The logins the draft mentions that have not been looked up yet.
lacking :: Model -> [Text]
lacking m = Set.toList (m.mentioned `Set.difference` m.known.asked)

-- | The machine's one step.
step :: Event -> Model -> (Model, [Effect])
step event m = case event of
  Took scope mentioned ->
    let moved = not (sameScope scope m.scope)
        took =
          m
            { scope
            , mentioned
            , ticket = if moved then m.ticket + 1 else m.ticket
            , known = if moved then noPeople else m.known
            }
     in case m.out of
          Just o -> (took {out = Just o {again = True}}, [])
          Nothing -> look took
  Checked t logins answer -> case m.out of
    Just o
      | o.ticket == t
      , not o.sending -> case answer of
          Settled l -> ended o (taken t logins l m)
          Sendable who known rest
            -- The scope the check said yes under holds: the logins go.
            | t == m.ticket, not (null rest) -> (m {out = Just o {sending = True}}, [Send t m.scope who known rest])
            | t == m.ticket -> ended o (taken t logins (Looked {found = known, unanswered = []}) m)
            -- Another scope since: nothing is sent.
            | otherwise -> ended o m
    _ -> (m, [])
  Sent t l -> case m.out of
    Just o | o.ticket == t, o.sending -> ended o (taken t o.logins l m)
    _ -> (m, [])

-- | Whether the send asked under this ticket may still go: it is the ask
-- out, and the scope it was asked under is still the model's. The preview
-- reads this in the step that starts the request, after the send's last
-- wait, so that nothing the preview took meanwhile is sent for.
mayStillSend :: Int -> Model -> Bool
mayStillSend t m = t == m.ticket && maybe False (\o -> o.ticket == t && o.sending) m.out

-- | The model with what a lookup asked under this ticket learned, if the
-- ticket is the scope's.
taken :: Int -> [Text] -> Looked -> Model -> Model
taken t logins l m
  | t == m.ticket = m {known = learned logins l m.known}
  | otherwise = m

-- | The model once the ask out ended its lookup: nothing is out, and what
-- is still lacking is asked if a draft came meanwhile.
ended :: Out -> Model -> (Model, [Effect])
ended o m
  | o.again = look free
  | otherwise = (free, [])
  where
    free = m {out = Nothing}

-- | Ask what is still lacking, if anything is and nothing is out.
look :: Model -> (Model, [Effect])
look m = case (m.out, lacking m) of
  (Nothing, logins@(_ : _))
    | not (waitsForPage m.scope) ->
        (m {out = Just Out {ticket = m.ticket, logins, sending = False, again = False}}, [Check m.ticket m.scope logins])
  _ -> (m, [])
