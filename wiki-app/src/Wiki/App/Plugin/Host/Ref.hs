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
import Wiki.Core.Id (PageId, SpaceId)
import Wiki.Core.Slug (Slug)

-- | 'PageRef' is a page by its space, the space's path, its path in the
-- space, and its id. A read of it ('Wiki.App.Plugin.Host.childRead') asks
-- for the page at the path, and refuses another page found there. The
-- host makes the link to the page from the two paths
-- ("Wiki.App.Route"'s @pageRoute@), where it holds the router. The
-- space's path is kept, not looked up again: the host may have found the
-- page in a space this tab does not list, at the path the server gave.
data PageRef = PageRef
  { space :: SpaceId
  , spacePath :: [Slug]
  , path :: [Slug]
  , page :: PageId
  }
  deriving stock (Eq, Show)
