-- | What a view knows about the people its Markdown mentions (@\@login@),
-- and what a lookup of them answers. The lookups themselves are
-- "Wiki.App.View.Body"'s ('Wiki.App.View.Body.askPeople'); this module
-- holds only the values, with nothing of Halogen, so that a view's machine
-- (the preview's, "Wiki.App.View.Preview.Machine") can hold them.
module Wiki.App.View.People
  ( People (..)
  , noPeople
  , unasked
  , answered
  , Looked (..)
  , answeredNone
  , foundOnly
  , learned
  , Checked (..)
  )
where

import Data.Set qualified as Set
import Protolude
import Wiki.Core.Id (UserId)
import Wiki.Core.Notification (mentionedIn)
import Wiki.Core.Version (Author)

-- | What a view knows about the people its Markdown mentions: the users
-- found, and every login looked up, found or not.
data People = People
  { found :: Map Text Author
  , asked :: Set Text
  }
  deriving stock (Eq, Show)

noPeople :: People
noPeople = People {found = mempty, asked = mempty}

-- | The logins these Markdown texts mention that have not been looked up
-- yet.
unasked :: People -> [Text] -> [Text]
unasked p bodies = Set.toList (foldMap mentionedIn bodies `Set.difference` p.asked)

-- | What is known after these logins were looked up.
answered :: [Text] -> Map Text Author -> People -> People
answered logins found p = People {found = found <> p.found, asked = Set.fromList logins <> p.asked}

-- | 'Looked' is what a lookup of people learned: the users found, and the
-- logins it could not answer for. Those were neither found nor known to
-- belong to nobody (the server was not reached, or a conversion of the
-- space runs), and are asked again later. Every other login asked is
-- answered: found, or known to belong to nobody.
data Looked = Looked
  { found :: Map Text Author
  , unanswered :: [Text]
  }
  deriving stock (Eq, Show)

-- | A lookup that answered for none of these logins.
answeredNone :: [Text] -> Looked
answeredNone logins = Looked {found = mempty, unanswered = logins}

-- | A lookup that found nobody else, and answered for every login.
foundOnly :: Map Text Author -> Looked
foundOnly found = Looked {found, unanswered = []}

-- | What is known after a lookup of these logins: the users found, and
-- every login it answered for asked. The logins it could not answer for
-- stay to be asked.
learned :: [Text] -> Looked -> People -> People
learned logins l = answered (Set.toList (Set.fromList logins `Set.difference` Set.fromList l.unanswered)) l.found

-- | 'Checked' is what the check before a lookup by login answers
-- ('Wiki.App.View.Body.checkPeople'): either the lookup is over
-- ('Settled': the users were known already, or were looked up among the
-- space's readers, or could not be), or the server says the page is plain
-- now and these logins may be sent to it ('Sendable'), for the user the
-- check found signed in, with the users the tab knew already. The send is a second step
-- ('Wiki.App.View.Body.sendPeople'), so that a view can drop it when what
-- the check was asked under has changed meanwhile: the logins of a text
-- are sent only while the check's answer still holds for the text.
data Checked
  = Settled Looked
  | Sendable UserId (Map Text Author) [Text]
  deriving stock (Eq, Show)
