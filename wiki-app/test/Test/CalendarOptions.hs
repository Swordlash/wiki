-- | The calendar's options for a reader ("Wiki.App.Plugin.Calendar.Options"):
-- the subscriptions read back as they were written, every other key and
-- every entry the calendar cannot read kept, a page listed once, at most
-- fifty, and a subscription taken back giving the options as they were.
module Test.CalendarOptions (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Protolude
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck
import Wiki.App.Plugin.Calendar.Options
import Wiki.Core.Id (PageId (..), SpaceId (..))

-- | A subscription to one of a few pages, so that the same page comes
-- again, in one of two spaces.
genSubscription :: Gen Subscription
genSubscription = do
  p <- choose (1 :: Int, 60)
  sp <- elements ["space-a", "space-b"]
  pure Subscription {page = PageId ("page-" <> show p), space = SpaceId sp}

-- | Options the calendar did not write all of: keys of their own, and
-- entries in the list it cannot read (not an object, a missing id, an id
-- that is not a string, a key it does not know beside the ids).
genOptions :: Gen (Maybe Value)
genOptions =
  frequency
    [ (1, pure Nothing)
    , (1, pure (Just (String "not an object")))
    , (6, Just . Object . KM.fromList <$> ((<>) <$> others <*> subscriptionsKey))
    ]
  where
    others = do
      n <- choose (0, 3)
      pure [(Key.fromText ("other-" <> show i), object ["n" .= i]) | i <- [1 :: Int .. n]]
    subscriptionsKey =
      frequency
        [ (1, pure [])
        , (4, (\es -> [("subscriptions", toJSON es)]) <$> listOf entry)
        , -- Another client's value of the key, of any shape but a list.
          (1, (\v -> [("subscriptions", v)]) <$> elements [String "all", Number 3, Bool True, Null, object ["page" .= ("page-1" :: Text)]])
        ]
    entry =
      frequency
        [ (5, (\s -> object ["page" .= s.page, "space" .= s.space]) <$> genSubscription)
        , (1, (\s -> object ["page" .= s.page, "space" .= s.space, "colour" .= ("red" :: Text)]) <$> genSubscription)
        , (1, pure (String "a stray entry"))
        , (1, (\s -> object ["page" .= s.page]) <$> genSubscription)
        , (1, pure (object ["page" .= (3 :: Int), "space" .= ("space-a" :: Text)]))
        ]

-- | The keys of options other than the subscriptions'.
othersOf :: Maybe Value -> KM.KeyMap Value
othersOf = \case
  Just (Object o) -> KM.delete "subscriptions" o
  _ -> mempty

-- | Options with an empty list of subscriptions taken as options without
-- the key, and an object left empty as no options.
withoutEmpty :: Maybe Value -> Maybe Value
withoutEmpty = \case
  Just (Object o)
    | Just (Array a) <- KM.lookup "subscriptions" o, null a -> if KM.null (KM.delete "subscriptions" o) then Nothing else Just (Object (KM.delete "subscriptions" o))
    | KM.null o -> Nothing
  other -> other

spec :: Spec
spec = describe "Wiki.App.Plugin.Calendar.Options" $ do
  prop "reads back the subscriptions written, each page once, in the order subscribed" $
    forAll (listOf genSubscription) $ \ss ->
      let written = foldl' (\o s -> either (const o) identity (subscribe s o)) Nothing ss
          expected = take maxSubscriptions (foldl' (\found s -> if any (\f -> f.page == s.page) found then found else found <> [s]) [] ss)
       in subscriptions written === expected

  prop "keeps every other key, and the entries it cannot read, through a subscription and its end" $
    forAll genOptions $ \options -> forAll genSubscription $ \s ->
      let subscribed = subscribe s options
          subscribedTo = either (const options) identity subscribed
          unreadable o = [v | Just (Object m) <- [o], Just (Array a) <- [KM.lookup "subscriptions" m], v <- toList a, v `notElem` [object ["page" .= x.page, "space" .= x.space] | x <- subscriptions o]]
          -- A subscription adds an entry only for a page not listed, under
          -- any space: then the list read is the one before with it at the
          -- end; else the options are as they were.
          inserted = not (isSubscribed s.page options) && length (subscriptions options) < maxSubscriptions
       in conjoin
            [ othersOf subscribedTo === othersOf options
            , othersOf (unsubscribe s.page subscribedTo) === othersOf options
            , unreadable subscribedTo === unreadable options
            , if inserted
                then subscriptions subscribedTo === subscriptions options <> [s]
                else subscribedTo === options
            ]

  prop "gives the options back when a subscription made is taken back, but for the key of an empty list" $
    forAll genOptions $ \options -> forAll genSubscription $ \s ->
      let subscribed = either (const Nothing) identity (subscribe s options)
          -- Options that are not an object hold nothing of the calendar's,
          -- and a subscription replaces them: what comes back is none. A
          -- value of the key that is not a list is replaced by the list.
          given = case options of
            Just (Object o)
              | Just (Array _) <- KM.lookup "subscriptions" o -> options
              | otherwise -> Just (Object (KM.delete "subscriptions" o))
            _ -> Nothing
       in not (isSubscribed s.page options) && length (subscriptions options) < maxSubscriptions ==>
            (withoutEmpty . unsubscribe s.page <$> subscribe s options) === Right (withoutEmpty given)
              .&&. isSubscribed s.page subscribed
              .&&. not (isSubscribed s.page (unsubscribe s.page subscribed))

  prop "gives the options back as they are, whatever their shape, when the page has no entry to take out" $
    forAll genOptions $ \options -> forAll genSubscription $ \s ->
      not (isSubscribed s.page options) ==> unsubscribe s.page options === options

  prop "reads a page's first entry only, and keeps the rest of a list with entries it cannot read" $
    forAll (listOf genSubscription) $ \ss ->
      let entries = concat [[String "stray", object ["page" .= s.page, "space" .= s.space], object ["page" .= s.page]] | s <- ss]
          options = Just (object ["subscriptions" .= entries, "theme" .= ("dark" :: Text)])
          firsts = foldl' (\found s -> if any (\f -> f.page == s.page) found then found else found <> [s]) [] ss
       in subscriptions options === firsts

  it "changes nothing for a page listed already under another space" $ do
    let listed = Just (object ["subscriptions" .= [object ["page" .= ("p" :: Text), "space" .= ("space-a" :: Text)], object ["page" .= ("p" :: Text), "space" .= ("space-b" :: Text)]]])
    subscribe Subscription {page = PageId "p", space = SpaceId "space-b"} listed `shouldBe` Right listed
    subscriptions listed `shouldBe` [Subscription {page = PageId "p", space = SpaceId "space-a"}]

  it "lists a page once, however often it is subscribed to" $ do
    let s = Subscription {page = PageId "p", space = SpaceId "s"}
        subscribedOnce = subscribe s Nothing
    (subscribedOnce >>= subscribe s) `shouldBe` subscribedOnce
    subscriptions (either (const Nothing) identity subscribedOnce) `shouldBe` [s]

  it "refuses a subscription more than fifty, with words for the reader, and changes nothing" $ do
    let fifty = foldl' (\o i -> either (panic . show) identity (subscribe Subscription {page = PageId ("p" <> show i), space = SpaceId "s"} o)) Nothing [1 :: Int .. 50]
    length (subscriptions fifty) `shouldBe` 50
    subscribe Subscription {page = PageId "one-more", space = SpaceId "s"} fifty `shouldBe` Left tooMany
    subscribe Subscription {page = PageId "p7", space = SpaceId "s"} fifty `shouldBe` Right fifty
    isLeft (subscribe Subscription {page = PageId "one-more", space = SpaceId "s"} fifty) `shouldBe` True

  it "reads nothing from options with no list, or a list that is not one" $ do
    subscriptions Nothing `shouldBe` []
    subscriptions (Just (object ["theme" .= ("dark" :: Text)])) `shouldBe` []
    subscriptions (Just (object ["subscriptions" .= ("all" :: Text)])) `shouldBe` []
    subscriptions (Just (String "x")) `shouldBe` []

  it "writes the ids alone, under the key subscriptions, beside the other keys" $
    subscribe Subscription {page = PageId "p-1", space = SpaceId "s-1"} (Just (object ["theme" .= ("dark" :: Text)]))
      `shouldBe` Right (Just (object ["theme" .= ("dark" :: Text), "subscriptions" .= [object ["page" .= ("p-1" :: Text), "space" .= ("s-1" :: Text)]]]))

  it "keeps another client's value of the key that is not a list when unsubscribing" $ do
    let theirs = Just (object ["subscriptions" .= ("all" :: Text), "theme" .= ("dark" :: Text)])
    unsubscribe (PageId "p") theirs `shouldBe` theirs
    unsubscribe (PageId "p") (Just (object ["subscriptions" .= ("all" :: Text)])) `shouldBe` Just (object ["subscriptions" .= ("all" :: Text)])

  it "clears the options when the last subscription goes and nothing else is left" $ do
    let s = Subscription {page = PageId "p", space = SpaceId "s"}
    (unsubscribe s.page <$> subscribe s Nothing) `shouldBe` Right Nothing
