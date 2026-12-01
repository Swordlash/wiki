-- | 'PageRef' is a page a plugin was handed by the host ("Wiki.App.Plugin"'s
-- @OwnPages@): where the page is, so that the host can read it and link to
-- it. Only the host makes one, in "Wiki.App.Plugin.Host", from a list of
-- the pages of a kind the plugin brings. A plugin cannot import this
-- module ("Test.PluginImports"), so it cannot make a reference to a page
-- it was not handed, and read that page.
module Wiki.App.Plugin.Host.Ref
  ( PageRef (..)
  )
where

import Protolude
import Wiki.App.Route (Route)
import Wiki.Core.Id (PageId, SpaceId)
import Wiki.Core.Slug (Slug)

-- | 'PageRef' is a page by its space, its path in the space, its id, and
-- the route that shows it. A read of it ('Wiki.App.Plugin.Host.childRead')
-- asks for the page at the path, and refuses another page found there.
data PageRef = PageRef
  { space :: SpaceId
  , path :: [Slug]
  , page :: PageId
  , route :: Route
  }
  deriving stock (Eq, Show)
