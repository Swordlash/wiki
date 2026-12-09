{-# LANGUAGE TemplateHaskell #-}

-- | 'FitWatch' is the measuring of slide cards laid out 1024 CSS pixels
-- wide (@jsbits/slide-fit.js@, WP5.97 of docs/PLAN.md): it scales the
-- cards in an element to the element's width, and measures how far each
-- card's content goes beyond its slide, again whenever the cards change.
-- The editor's preview of a presentation reads the measures; a viewer of
-- one embedded in a page uses the scaling alone.
module Wiki.App.SlideFit
  ( FitWatch
  , watchFits
  , stopFits
  , measureAgain
  , SlideFollow
  , followSlides
  , stopFollowing
  , focusInside
  , keepFocus
  )
where

import Halogen.JSBits (Callback, Safety (..), browserJS, freeCallback, inBrowser, jsValText, mkSyncCallback)
import Protolude
-- With its constructor: the FFI passes the value inside the newtype.
import Web.DOM.Internal.Types (Element (..))

$( browserJS
     ["jsbits/slide-fit.js"]
     [ ("js_fit_watch", "wiki_fit_watch", Safe, [t|Element -> Callback -> IO Int|])
     , ("js_fit_stop", "wiki_fit_stop", Safe, [t|Int -> IO ()|])
     , ("js_fit_again", "wiki_fit_again", Safe, [t|Int -> IO ()|])
     , ("js_slides_follow", "wiki_slides_follow", Safe, [t|Element -> IO Int|])
     , ("js_slides_follow_stop", "wiki_slides_follow_stop", Safe, [t|Int -> IO ()|])
     , ("js_slides_focus_inside", "wiki_slides_focus_inside", Safe, [t|Element -> IO Bool|])
     , ("js_slides_keep_focus", "wiki_slides_keep_focus", Safe, [t|Element -> Bool -> IO ()|])
     ]
 )

-- | A measuring started: its number in @jsbits/slide-fit.js@ and the
-- callback the measures come through, freed when it stops.
data FitWatch = FitWatch Int Callback

-- | Start measuring the cards in an element. Each measure is given to the
-- handler as JSON: for each card, in order, how far its content's bottom
-- is below its body's room and how far it is wider, in lines, or @null@
-- for a card not laid out. Natively there is no browser, and nothing is
-- measured.
watchFits :: (MonadIO m) => Element -> (Text -> IO ()) -> m (Maybe FitWatch)
watchFits element heard
  | inBrowser = liftIO $ do
      callback <- mkSyncCallback (heard . jsValText)
      i <- js_fit_watch element callback
      pure (Just (FitWatch i callback))
  | otherwise = pure Nothing

-- | Stop measuring, and free the callback.
stopFits :: (MonadIO m) => FitWatch -> m ()
stopFits (FitWatch i callback) = liftIO (js_fit_stop i >> freeCallback callback)

-- | Measure again soon: what the last measures were taken for changed,
-- though the cards' layout may not have (a blank line added, the theme's
-- name changed for the same colours), and nothing else would measure.
measureAgain :: (MonadIO m) => FitWatch -> m ()
measureAgain (FitWatch i _) = liftIO (js_fit_again i)

-- | 'SlideFollow' is the keeping in sight of the slide the cursor is in,
-- in an element of slide cards (@jsbits/slide-fit.js@): its number there.
-- The element says which slide by its @data-cursor-slide@ (empty for a
-- deck no editor is writing), and whether every slide or that one alone
-- is shown by its @data-cursor-shows@. When either changes while the cards
-- are shown, or what the cards scroll in changes (the pane beside the text
-- or the window), and once each time the cards come to be shown (the
-- editor's pane opened), what the cards scroll in goes to that card's top.
-- So does the first render of cards with a cursor's slide. While the cards
-- are not shown nothing is scrolled, and nothing is kept for later. It
-- runs whether or not the cards are measured.
newtype SlideFollow = SlideFollow Int

-- | Start keeping the cursor's slide in sight in an element. Natively
-- there is no browser, and nothing to scroll.
followSlides :: (MonadIO m) => Element -> m (Maybe SlideFollow)
followSlides element
  | inBrowser = liftIO (Just . SlideFollow <$> js_slides_follow element)
  | otherwise = pure Nothing

-- | Stop keeping it in sight.
stopFollowing :: (MonadIO m) => SlideFollow -> m ()
stopFollowing (SlideFollow i) = liftIO (js_slides_follow_stop i)

-- | Whether the focus is inside the element given (the preview's box
-- around the cards and the buttons), the element included. Read before a
-- render that may change the slide shown alone, for 'keepFocus' after it.
-- Natively there is no focus: never.
focusInside :: (MonadIO m) => Element -> m Bool
focusInside element
  | inBrowser = liftIO (js_slides_focus_inside element)
  | otherwise = pure False

-- | After a render of the preview's box, when the focus was inside it
-- before ('focusInside'): the box takes the focus if the element that has
-- it is gone, hidden in a slide no longer shown, or disabled (a button at
-- the deck's end). The browser would give the focus to the page's body,
-- and the arrows would no longer reach the preview. An element still
-- there, shown and enabled keeps the focus. Called in the step that
-- renders, without a wait.
keepFocus :: (MonadIO m) => Element -> Bool -> m ()
keepFocus element wasInside
  | inBrowser = liftIO (js_slides_keep_focus element wasInside)
  | otherwise = pass
