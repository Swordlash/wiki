-- | Links, as the plugins' interface ("Wiki.Plugin") gives them: a 'Link'
-- to a place of the wiki, a 'LinkClick' on one, and the operations that
-- draw and follow them. "Wiki.Plugin" re-exports the types without their
-- constructors, and every operation but 'linkTo'.
--
-- Making a link is the host's: 'linkTo' and the constructors are here, in
-- the host's library, wiki-plugin-api:host, which a plugin package does
-- not list ("Test.PluginImports"). The equality
-- of links assumes the application's one router (two equal routes of two
-- routers with different bases would be equal links with different
-- addresses), so a plugin must not make a link over a router of its own.
module Wiki.Plugin.Internal.Link
  ( Link (..)
  , linkTo
  , LinkClick (..)
  , linkProps
  , linkAddress
  , followLink
  , openLink
  )
where

import DOM.HTML.Indexed qualified as I
import Halogen qualified as H
import Halogen.HTML.Properties qualified as HP
import Halogen.Router (Follow, Router)
import Halogen.Router qualified as Router
import Protolude

-- | 'Link' is a link to a place of the wiki that the host chose (a
-- plugin's settings, a page), which the application follows itself
-- ('linkProps', 'followLink', 'openLink', 'linkAddress'). A plugin cannot name the wiki's routes:
-- the host makes each link, and the plugin draws it and follows its
-- clicks.
--
-- A link holds the application's router and a route of it. The type of the
-- routes is hidden: the interface does not know the application's routes,
-- so that it can live in a package the application depends on. 'Typeable'
-- lets two links be compared, and 'Eq' compares their routes.
data Link = forall route. (Eq route, Typeable route) => Link (Router route) route

-- | Two links are the same when they lead to the same route: the
-- application has one router. A surface given an input equal to the one
-- it has draws nothing again. Links whose routes are of different types
-- are never the same; the application makes none.
instance Eq Link where
  Link _ a == Link _ b = Just a == cast b

-- | The link to a route of this router: for the host, which makes the
-- capabilities and the inputs.
linkTo :: (Eq route, Typeable route) => Router route -> route -> Link
linkTo = Link

-- | 'LinkClick' is a plain click on a 'Link', to follow. It keeps the
-- router of the link it was made on, since the route's type is hidden.
data LinkClick = forall route. (Typeable route) => LinkClick (Router route) (Follow route)

-- | The properties of an @\<a>@ that is a 'Link': its address, and its
-- plain click, handed to the component as an action.
linkProps :: Link -> (LinkClick -> action) -> [HP.IProp I.HTMLa action]
linkProps (Link router route) onFollow = Router.linkProps router (onFollow . LinkClick router) route

-- | The address a 'Link' points at, as 'linkProps' puts it in the
-- @href@: for a link that a library draws, in an element the surface holds
-- by ref (the calendar's month), which gives its plain click to the
-- surface ('openLink') and leaves any other to the browser.
linkAddress :: Link -> Text
linkAddress (Link router route) = Router.href router route

-- | Follow a plain click on a 'Link', through the link's router. The
-- click's own router is used when the two routers' routes are of
-- different types, which the application, with one router, never makes.
followLink :: (MonadIO m) => Link -> LinkClick -> H.HalogenM st act slots output m ()
followLink (Link router _) (LinkClick own f) = Router.follow (fromMaybe own (cast router)) f

-- | Go to the place of a 'Link', as following a click on it does, for a
-- click that was not on an @\<a>@: one inside an element a library draws,
-- which tells the surface in an event of its own (the calendar's month).
-- The router goes there in this step.
openLink :: (MonadIO m) => Link -> H.HalogenM st act slots output m ()
openLink (Link router route) = H.sync (Router.navigate router route)
