-- | The fields of a name that a form keeps in small letters, the real
-- components on the in-memory DOM ("Test.Harness.MemDom"): the name of a
-- sign-in provider in the server's settings ("Wiki.App.View.Server") and
-- the name of a kind of box ("Wiki.App.View.BoxKindForm").
--
-- Each form keeps the name typed in small letters and renders it. Halogen
-- writes a text field's value only when the value rendered differs from the
-- value rendered last. A capital typed over the same small letter leaves
-- the name as it was, so the render writes nothing, and the field would
-- keep the capital: the form writes the field itself. Without that write,
-- the field holds "gO" here.
module Test.NameFieldsDom (spec) where

import Halogen.Router qualified as Router
import Halogen.VDom.DOM.Monad (MemDOM, runMemDOM)
import Protolude hiding (find)
import Test.Harness.MemDom (PropScalar (..), View, click, element, property, settle, typeInto, viewContext, withView)
import Test.Hspec
import Wiki.App.Backend.Mem (MemWiki, newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State (MemState (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Route (Route (..), route)
import Wiki.App.View.BoxKindForm qualified as BoxKindForm
import Wiki.App.View.Server qualified as Server
import Wiki.Core.Id (UserId (..))

spec :: Spec
spec = describe "a name field that keeps small letters" $ do
  it "shows a provider's name in small letters after a capital is typed over the same letter (Wiki.App.View.Server)" $ do
    wiki <- newMemWiki ((demoState demoNow) {current = Just (UserId "user-admin")})
    let run :: MemWiki MemDOM a -> MemDOM a
        run = runMemWiki wiki
        name = ".server-provider-form input[name=name]"
    router <- runMemDOM (run (Router.newRouter "/" Unknown route))
    withView run Server.component Server.Input {context = viewContext router 0} $ \view -> do
      settle view
      click view ".server-provider-add"
      settle view
      typedShows view name "go" "go"
      typedShows view name "gO" "go"
      typedShows view name "Google" "google"
    Router.stop router

  it "shows a box kind's name in small letters after a capital is typed over the same letter (Wiki.App.View.BoxKindForm)" $
    withView identity BoxKindForm.component BoxKindForm.Input {kind = Nothing, busy = False} $ \view -> do
      settle view
      let kind = ".server-box-form input[name=kind]"
      typedShows view kind "note" "note"
      typedShows view kind "noTe" "note"
      typedShows view kind "Fun-Fact" "fun-fact"

-- | Type a text into a field, as a reader replaces what it holds, and
-- check the text the field holds once the view is done.
typedShows :: View q i o -> Text -> Text -> Text -> Expectation
typedShows view selector typed shown = do
  typeInto view selector typed
  settle view
  (element view selector >>= property "value") `shouldReturn` Just (ScalarText shown)
