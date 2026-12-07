-- | The writing assistant's chats as the host and the plugin share them:
-- what a chat is opened with ('Opening'), what it hears ('Heard'), and an
-- open chat ('Talk'). "Wiki.Plugin.Capability.Assistant" gives them to the
-- assistant's plugin, 'Talk' without its fields; "Wiki.App.Assistant"
-- makes and reads a 'Talk' with them. They are here, in the interface's
-- package, because the capability names them, and the capability cannot
-- import the application.
--
-- A plugin does not import this module: a 'Talk' holds the browser's
-- callback and the chat's number, which only the host may make. The
-- module is in the host's library, wiki-plugin-api:host, which a plugin
-- package does not list ("Test.PluginImports").
module Wiki.Plugin.Internal.Assistant
  ( Talk (..)
  , Opening (..)
  , Heard (..)
  )
where

import Data.Aeson (FromJSON (..), Value (Object), withObject, (.:))
import Halogen.JSBits (Callback)
import Protolude
import Wiki.Core.Assistant (AssistantError (..), ErrorKind (..), Ready, Usage)

-- | 'Talk': an open chat. It holds the chat's number in the browser-side
-- code, the callback its events come back through, which closing the chat
-- frees, and the handler the events go to.
data Talk = Talk
  { chat :: Int
  , callback :: Maybe Callback
  , heard :: Heard -> IO ()
  , blocked :: Maybe AssistantError
  -- ^ Why no message can be sent, when the page's policy refuses the
  -- chat's address ('blockedBy'): each message then fails with it.
  }

-- | 'Opening': what a chat is opened with. The provider, the model and the
-- key to use, and the request without its conversation
-- ("Wiki.Core.Assistant.Prompt").
data Opening = Opening
  { ready :: Ready
  , request :: Value
  }

-- | 'Heard': an event of one turn of the model.
data Heard
  = -- | Text the model wrote, as it streams.
    HeardText Text
  | -- | A piece of the summary of its thinking, as it streams. Anthropic
    -- and OpenAI send one when the request asks for it
    -- ("Wiki.Core.Assistant.Prompt") and the model thought; a model that
    -- did not think sends none.
    HeardThinking Text
  | -- | The model began writing a call of the tool named. The whole call
    -- follows as 'HeardCall' once its input is written, which for a long
    -- edit takes a while.
    HeardToolStart Text
  | -- | A tool call, by its number in the chat: the tool's name and its
    -- input. The turn waits for 'answerCall'.
    HeardCall Int Text Value
  | -- | The tokens of one request of the turn, once it finished: one per
    -- round of its tool loop, when the service reports them.
    HeardUsage Usage
  | -- | No conversation took the message: the provider's chat could not be
    -- made (its script did not load), and the next message starts a new
    -- one, empty. 'HeardFailed' or 'HeardStopped' follows.
    HeardUnsent
  | -- | The turn ended.
    HeardDone
  | -- | The turn was stopped.
    HeardStopped
  | -- | The turn failed.
    HeardFailed AssistantError
  deriving stock (Eq, Show)

instance FromJSON Heard where
  parseJSON = withObject "Heard" $ \o ->
    o .: "type" >>= \case
      "text" -> HeardText <$> o .: "text"
      "thinking" -> HeardThinking <$> o .: "text"
      "tool-start" -> HeardToolStart <$> o .: "name"
      "tool" -> HeardCall <$> o .: "call" <*> o .: "name" <*> o .: "input"
      "usage" -> HeardUsage <$> parseJSON (Object o)
      "unsent" -> pure HeardUnsent
      "done" -> pure HeardDone
      "stopped" -> pure HeardStopped
      "error" -> HeardFailed <$> parseJSON (Object o)
      other -> pure (HeardFailed (AssistantError Failed Nothing ("An event of a kind not known: " <> other)))
