-- | The calendar's options for a reader, as the server keeps them for the
-- plugin ("Wiki.App.Plugin"'s options): the calendars the reader
-- subscribed to, whose entries the start page's "Today" shows.
--
-- The options are one JSON value, kept in the clear on the server. The
-- subscriptions are its key @subscriptions@, a list of the calendars'
-- ids only, never their names, since a name of a calendar in an encrypted
-- space must not reach the server:
--
-- > {"subscriptions": [{"page": "<page id>", "space": "<space id>"}]}
--
-- The page's id names the calendar. The space's id is where the page was
-- when the reader subscribed: a hint, since a page can move.
--
-- Reading is tolerant: options that are not an object, a missing key, an
-- entry that is not an object with the two ids, and any key not known
-- here are passed over, and lose nothing of the rest. Writing changes the
-- list alone: every other key of the value is kept, and so is an entry of
-- the list that cannot be read. A page is listed once. A reader has at
-- most 'maxSubscriptions'.
module Wiki.App.Plugin.Calendar.Options
  ( Subscription (..)
  , subscriptions
  , isSubscribed
  , subscribe
  , unsubscribe
  , maxSubscriptions
  , tooMany
  )
where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KM
import Protolude
import Wiki.Core.Id (PageId (..), SpaceId (..))

-- | 'Subscription' is one calendar a reader subscribed to: its page, and
-- the space the page was in when they subscribed.
data Subscription = Subscription
  { page :: PageId
  , space :: SpaceId
  }
  deriving stock (Eq, Show)

-- | The most calendars a reader subscribes to. An entry takes about 90
-- bytes of JSON, and a plugin's options at most 16 kB, so this leaves room;
-- the start page reads each calendar's days on every visit, which is the
-- bound that counts.
maxSubscriptions :: Int
maxSubscriptions = 50

-- | What the reader is told when they would subscribe to one calendar
-- more than 'maxSubscriptions'.
tooMany :: Text
tooMany = "You are subscribed to " <> show maxSubscriptions <> " calendars, the most there can be. Unsubscribe from one to subscribe to this one."

-- | The key of the subscriptions in the options.
key :: Key
key = "subscriptions"

-- | The subscriptions in the options, in their order, each page once (its
-- first entry). None when there are no options, or the options have none.
subscriptions :: Maybe Value -> [Subscription]
subscriptions options = foldl' keep [] (mapMaybe entry (listed options))
  where
    keep found s
      | any (\f -> f.page == s.page) found = found
      | otherwise = found <> [s]

-- | Whether the options hold a subscription to this page.
isSubscribed :: PageId -> Maybe Value -> Bool
isSubscribed p options = any (\s -> s.page == p) (subscriptions options)

-- | The options with a subscription to this calendar added at the end of
-- the list: unchanged when the page is listed already; refused, with what
-- to tell the reader ('tooMany'), when the reader has 'maxSubscriptions'.
-- Options that are not an object are replaced by one: they hold nothing
-- the calendar can read.
subscribe :: Subscription -> Maybe Value -> Either Text (Maybe Value)
subscribe s options
  | isSubscribed s.page options = Right options
  | length (subscriptions options) >= maxSubscriptions = Left tooMany
  | otherwise = Right (Just (withList (listed options <> [object ["page" .= s.page, "space" .= s.space]]) options))

-- | The options without the subscription to this page. When the list is
-- then empty, the key goes; when nothing is left of the options, they are
-- cleared ('Nothing'), as they were before the first subscription. When
-- the options hold no entry for the page, they are returned as they are,
-- so nothing is written: a value of the key that is not a list (another
-- client's) is not dropped for a list it never held.
unsubscribe :: PageId -> Maybe Value -> Maybe Value
unsubscribe p options
  | not (any (\v -> ((\s -> s.page) <$> entry v) == Just p) (listed options)) = options
  | otherwise = case [v | v <- listed options, ((\s -> s.page) <$> entry v) /= Just p] of
      [] -> case options of
        Just (Object o)
          | KM.null (KM.delete key o) -> Nothing
          | otherwise -> Just (Object (KM.delete key o))
        other -> other
      rest -> Just (withList rest options)

-- | The entries of the list as they are written, read or not.
listed :: Maybe Value -> [Value]
listed = \case
  Just (Object o) | Just (Array a) <- KM.lookup key o -> toList a
  _ -> []

-- | The options with this list as their subscriptions, every other key
-- kept.
withList :: [Value] -> Maybe Value -> Value
withList entries = \case
  Just (Object o) -> Object (KM.insert key written o)
  _ -> Object (KM.singleton key written)
  where
    written = toJSON entries

-- | One entry of the list, when it is an object with the page's and the
-- space's ids as strings.
entry :: Value -> Maybe Subscription
entry = \case
  Object o
    | Just (String p) <- KM.lookup "page" o
    , Just (String sp) <- KM.lookup "space" o ->
        Just Subscription {page = PageId p, space = SpaceId sp}
  _ -> Nothing
