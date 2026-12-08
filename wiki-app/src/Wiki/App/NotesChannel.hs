{-# LANGUAGE TemplateHaskell #-}

-- | 'NotesLink' is how a presentation ("Wiki.App.View.Slides") and its
-- speaker's notes in a window of their own ("Wiki.App.View.SpeakerNotes")
-- reach each other (WP5.150 of docs/PLAN.md): the browser's
-- @BroadcastChannel@ between windows of one origin, and @window.open@ for
-- the notes window (@jsbits/notes-channel.js@). The views are given it in
-- their input: the shell gives 'browserLink', and a native test gives one
-- of its own, which speaks as the other window would.
module Wiki.App.NotesChannel
  ( NotesLink (..)
  , Joined (..)
  , browserLink
  , noLink
  )
where

import Halogen.JSBits (Callback, JSText, Safety (..), browserJS, freeCallback, inBrowser, jsValText, mkSyncCallback, toJSText)
import Protolude

$( browserJS
     ["jsbits/notes-channel.js"]
     [ ("js_notes_join", "wiki_notes_join", Safe, [t|JSText -> JSText -> Callback -> IO Int|])
     , ("js_notes_post", "wiki_notes_post", Safe, [t|Int -> JSText -> IO ()|])
     , ("js_notes_leave", "wiki_notes_leave", Safe, [t|Int -> IO ()|])
     , ("js_notes_open", "wiki_notes_open", Safe, [t|JSText -> JSText -> IO Bool|])
     ]
 )

-- | 'NotesLink': 'join' joins the channel a name names, with a farewell
-- (posted when the window's page goes, closed or reloaded; empty for
-- none), gives each message heard on it to the handler, and returns how
-- to post and how to leave. It does not wait, so that it runs in the step
-- that keeps what it returns. 'openWindow' opens the notes window at an
-- address, by a name, or brings the window of that name forward if it is
-- open already.
data NotesLink = NotesLink
  { join :: Text -> Text -> (Text -> IO ()) -> IO Joined
  , openWindow :: Text -> Text -> IO ()
  }

-- | 'Joined' is a window's place on the channel: how to post a message on
-- it, and how to leave it, which frees what listening holds.
data Joined = Joined
  { post :: Text -> IO ()
  , leave :: IO ()
  }

-- | The browser's channel and windows. Natively there is no browser:
-- nothing is heard, posting does nothing and no window opens.
browserLink :: NotesLink
browserLink
  | inBrowser =
      NotesLink
        { join = \name farewell heard -> do
            callback <- mkSyncCallback (heard . jsValText)
            number <- js_notes_join (toJSText name) (toJSText farewell) callback
            pure Joined {post = js_notes_post number . toJSText, leave = js_notes_leave number >> freeCallback callback}
        , openWindow = \address name -> void (js_notes_open (toJSText address) (toJSText name))
        }
  | otherwise = noLink

-- | A link to nothing: no channel and no window.
noLink :: NotesLink
noLink =
  NotesLink
    { join = \_ _ _ -> pure Joined {post = const pass, leave = pass}
    , openWindow = \_ _ -> pass
    }
