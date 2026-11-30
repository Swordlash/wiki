-- | The host's side of the plugins' capabilities ("Wiki.App.Plugin"): the
-- records of functions a plugin gets, made from the application's classes
-- and the views' context. The editor and the settings page make them as
-- they render, for one plugin; a plugin never imports this module.
module Wiki.App.Plugin.Host
  ( capabilities
  , documentOf
  , childRead
  )
where

import Control.Monad.IO.Unlift (MonadUnliftIO, withRunInIO)
import Protolude
import Web.DOM.Internal.Types (Element)
import Wiki.App.Assistant (MonadAssistant (..), closeKeyOwner, openKeyOwner)
import Wiki.App.Assistant.Sync (MonadVault, Owned, owned)
import Wiki.App.Backend (MonadLoad (..), MonadWiki (..), Session (..))
import Wiki.App.Editor.Browser (currentText, focusText, proposeEdit, trackedChanges)
import Wiki.App.Plugin (Capabilities (..), Document (..), Local (..), Manifest (..), PageText (..), SecretField (..), Secrets (..), Unavailable (..), linkTo)
import Wiki.App.Plugin.Capability.Assistant (AssistantCapabilities (..), Models (..))
import Wiki.App.Plugin.Host.Secrets (loadLocal, putSecret, readSecretsHere, refreshSecrets, removeSecret, saveLocal)
import Wiki.App.Route (Route (UserSettings), SettingsSection (AssistantSection, SecuritySection))
import Wiki.App.View.Common (Context (..), errorMessage)
import Wiki.App.View.SecretField qualified as SecretField
import Wiki.Core.Id (PageId, SpaceId, UserId)
import Wiki.Core.Page (Page (..))
import Wiki.Core.Slug (Slug)
import Wiki.Core.User (User (..))

-- | The capabilities of one plugin, by its manifest, in a view with this
-- context. A plugin's settings are the writing assistant's section: the
-- assistant is the one plugin with settings.
--
-- The plugin's secrets and its cache are the reader's: the user signed in
-- in the context, closed over with the plugin's manifest. The field of a
-- secret is made for the same reader, and its slot names the session's
-- number ('Wiki.App.Plugin.FieldSlot'): when the reader changes, a new
-- field is mounted.
capabilities :: (Typeable m, MonadAssistant m, MonadVault m, MonadUnliftIO m) => Context -> Manifest -> Capabilities m
capabilities context manifest =
  Capabilities
    { here = assistantHere
    , secure = secureContext
    , optionsLink = linkTo context.router (UserSettings AssistantSection)
    , secrets =
        Secrets
          { get = maybe (pure (Left NoUser)) (\u -> ownedFor u (readSecretsHere u manifest)) user
          , refresh = for_ user (\u -> ownedFor u (refreshSecrets u manifest))
          , put = \name value -> maybe (pure (Left signedOut)) (\u -> ownedFor u (putSecret u manifest name value)) user
          , remove = \name -> maybe (pure (Left signedOut)) (\u -> ownedFor u (removeSecret u manifest name)) user
          , field = SecretField {component = SecretField.component user manifest (linkTo context.router (UserSettings SecuritySection)), reader = (context.sessionNumber, user)}
          , changes = secretsChanges
          }
    , local =
        Local
          { load = maybe (pure Nothing) (\u -> loadLocal u manifest.id) user
          , save = \v -> maybe (pure (Left signedOut)) (\u -> saveLocal u manifest.id v) user
          }
    , assistant =
        AssistantCapabilities
          { models =
              Models
                { scripted = scriptedInstalled
                , prepare = prepareAssistant
                , open = openTalk
                , say = sayTo
                , answer = answerCall
                , stop = stopTalk
                , close = closeTalk
                , check = checkKey
                , list = listModels
                }
          , services = context.session.assistantServices
          }
    }
  where
    user = (\u -> u.id) <$> context.session.user
    signedOut = "Nobody is signed in."

-- | Run an operation of the user's vault with the keys it registers in
-- the page under an owner of its own, let go when it ends, however it
-- ends: a plugin's handler cut off while it waits (its view closed) leaves
-- no key of it in the page.
ownedFor :: (MonadUnliftIO m) => UserId -> Owned m a -> m a
ownedFor u act = withRunInIO (\run -> bracket (openKeyOwner u) closeKeyOwner (\o -> run (owned o act)))

-- | The editor's text, reached through CodeMirror's host element
-- ("Wiki.App.Editor.Browser").
documentOf :: Element -> Document
documentOf host =
  Document
    { text = currentText host
    , focus = focusText host
    , propose = proposeEdit host
    , tracked = trackedChanges host
    }

-- | The read of a page under the page a kind's surface shows
-- ("Wiki.App.Plugin"'s 'Wiki.App.Plugin.Child'): the page at this path of
-- its space, as the page view reads a page ('getPage'), decrypted in this
-- browser in an encrypted space. A page found at the path that is not the
-- one with this id (the page moved, and another took its place since the
-- list was read) is refused. What the backend cannot reach is an answer
-- too ('attempt'), so that the read always answers. A read records nothing
-- on the server.
--
-- The read always asks the server. On the route the page started at, the
-- HTTP backend answers page content from what it read before, refusals
-- and older versions of a page included, so that the program's first
-- render matches the page the server rendered; a read of a day's page
-- needs the page as it is now, not a copy (one kept from a failed read,
-- or of a version the list read since has passed). So the read first ends
-- that keeping ('endPreload'), as the live preview does when its page's
-- attachments change. That is safe: a kind's surface reads its pages only
-- after its first render, once the browser has drawn what it shows (the
-- calendar, once its month tells its range), when the page the server
-- rendered has long been taken over; ending the keeping again is cheap
-- (it drops the page content kept, which there is no more of, and tells
-- no view), and from then on the tab reads page content from the server,
-- as it does after any first move to another address.
childRead :: (MonadLoad m) => SpaceId -> [Slug] -> PageId -> m (Either Text PageText)
childRead space path pid = do
  endPreload
  attempt (getPage space path) <&> \case
    Right (Right p)
      | p.id == pid -> Right PageText {id = p.id, title = p.title, body = p.body, updatedAt = p.updatedAt}
      | otherwise -> Left "Another page is at this page's address now."
    Right (Left e) -> Left (errorMessage e)
    Left e -> Left (errorMessage e)
