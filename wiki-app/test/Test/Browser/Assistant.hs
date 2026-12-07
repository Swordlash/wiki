{-# LANGUAGE TemplateHaskell #-}

-- | The writing assistant in a browser, in the editor, over the demo's
-- wiki, with the scripted provider (@jsbits/assistant.js@) answering as a
-- model would: a message sent with a selection, whose answer streams in and
-- whose tool call edits the page as a tracked change, accepted (and then
-- undone as usual) or rejected; two edits in one turn, an insertion at the
-- end, and Reject all; an edit whose text is not in the page, refused with
-- the tool's answer and followed by the model's text; a turn stopped, by
-- Stop and by closing the panel; a new conversation begun with New; what
-- the panel shows while the model
-- works: "Thinking" with its dots, the seconds waited and the thinking's
-- summary, a status line while a tool call is written, a cursor at the
-- end of streaming text, the time, duration and tokens of each message,
-- and the conversation's tokens;
-- Close and Escape; the effort, from the settings' default and changed
-- for one conversation; an error shown without anything like a key in
-- it; the models offered, the provider's own list grouped; a bubble per
-- provider with a key, or one without any; a provider that cannot be
-- reached, said so and tried again; OpenAI's API at another address
-- without a key; Anthropic's API at a gateway, whose refusal of the key
-- says to paste a new one and links to the settings; and the settings
-- page: keys kept per user, forgotten, and tested, the list of models
-- fetched with a key, the default effort per provider, the page's cap,
-- and Anthropic's base URL, kept, with what a refused key and no
-- connection say there;
-- a typed key tested before it is kept, kept only when the provider
-- accepts it, and the connection to another address tested without a
-- key; the two modes, Ask, whose request has the tools
-- turned off and whose model's edit is refused, and Agent, kept in the
-- settings and chosen above the conversation with the model and the
-- effort; the text's selection kept in sight while the message box has
-- the focus; and a presentation edited slide by slide, its rows showing
-- the changes in their ranges, a closed row the assistant writes in
-- opening without the focus, a change across two rows shown in both, and
-- accept and reject on the change in a row. The
-- providers themselves cannot be reached from here (the script answers
-- for all of them on a test's page): they are tested over their SDKs by
-- toolchain/test-assistant.mjs.
module Test.Browser.Assistant (spec) where

import Control.Monad.UUID (MonadUUID)
import Data.Aeson (Value, decodeStrict, encode, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types qualified as Aeson
import Data.ByteString.Lazy qualified as BSL
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text qualified as T
import Halogen.JSBits (JSText, Safety (..), browserJS, fromJSText, toJSText)
import Halogen.VDom.DOM.Monad.Class (MonadBrowserDOM)
import Protolude hiding (find, replace)
import System.IO.Unsafe (unsafePerformIO)
import Test.Browser.Http (Asked (..), answerWith, askedNow, holdNext, holdingEnv, release, serveDemo, servePlugins, serverStarts, serverStops, startServerOver)
import Test.Browser.Mount (slugs)
import Test.Browser.Mount qualified as Mount
import Test.Browser.Text (editorText, markdown, untilFocusTaken)
import Test.Hspec.Halogen
import Test.LegacyKeys (Keys, changeKeys)
import Web.Storage.IndexedDB (MonadIndexedDB)
import Wiki.Api.Plugins (PluginId (..), Plugins)
import Wiki.Api.ServerSettings (AssistantApi (..), AssistantService (..))
import Wiki.Api.Types (SessionInfo (..))
import Wiki.App.Assistant (MonadAssistant (..))
import Wiki.App.Assistant.Sync (MonadVault)
import Wiki.App.Backend (MonadWiki (..), Session (..), WikiError, session)
import Wiki.App.Backend.Http (HttpEnv, browserTransport, newHttpEnv, runHttpWiki)
import Wiki.App.Backend.Mem (newMemWiki, runMemWiki)
import Wiki.App.Backend.Mem.State qualified as M
import Wiki.App.Backend.Plugins (MonadPlugins (..))
import Wiki.App.Demo (demoNow, demoState)
import Wiki.App.Islands (MonadIslands)
import Wiki.App.Plugin.Host.Secrets (deviceSecretsSlot, loadLocal, localSlot, readSecrets)
import Wiki.App.Plugin.Registry (assistantId, manifests, optionsFor)
import Wiki.App.Route (Route (..), SettingsSection (..))
import Wiki.App.Shell qualified as Shell
import Wiki.Core.Assistant (ApiKey (..), Mode (..), ModelName (..), Provider (..), ProviderSettings (..), Settings (..), aboutTokens, chooseProvider, defaultSettings, settingsOf, withBaseUrl, withEffort, withKey, withMode, withModel)
import Wiki.Core.Assistant.Reference (markdownReference)
import Wiki.Core.Assistant.Split (fromParts)
import Wiki.Core.Id (UserId (..))
import Wiki.Core.Page (Page (id, updatedAt))
import Wiki.Core.PageKind qualified as Kind
import Wiki.Core.Space (Space (id))
import Wiki.Core.Url (Url (..))
import Wiki.Core.User (Standing (..))
import Wiki.Plugin (Manifest (..))

$( browserJS
     ["jsbits/test-assistant.js"]
     [ ("js_script", "wiki_test_assistant_script", Safe, [t|JSText -> IO ()|])
     , ("js_forget", "wiki_test_assistant_forget", Safe, [t|IO ()|])
     , ("js_requests", "wiki_test_assistant_requests", Safe, [t|IO JSText|])
     , ("js_answers", "wiki_test_assistant_answers", Safe, [t|IO JSText|])
     , ("js_select", "wiki_test_editor_select", Safe, [t|Int -> Int -> IO Bool|])
     , ("js_choose", "wiki_test_choose", Safe, [t|JSText -> JSText -> IO Bool|])
     , ("js_lists", "wiki_test_assistant_lists", Safe, [t|JSText -> IO Bool|])
     , ("js_check", "wiki_test_assistant_check", Safe, [t|JSText -> IO Bool|])
     , ("js_checks", "wiki_test_assistant_checks", Safe, [t|IO JSText|])
     , ("js_hold_check", "wiki_test_assistant_hold_check", Safe, [t|IO Bool|])
     , ("js_holding", "wiki_test_assistant_holding", Safe, [t|IO Int|])
     , ("js_let_go", "wiki_test_assistant_let_go", Safe, [t|IO ()|])
     , ("js_click_twice", "wiki_test_click_twice", Safe, [t|JSText -> IO Bool|])
     , ("js_refuse_options", "wiki_test_assistant_refuse_options", Safe, [t|JSText -> IO ()|])
     , ("js_has_focus", "wiki_test_assistant_has_focus", Safe, [t|JSText -> IO Bool|])
     ]
 )

-- The reads look once, with the program quiet. A turn of the model's is
-- the panel's work until it ends (the panel waits for its end in an
-- 'H.async'), so a read after Send sees the whole answer. What the test
-- holds on purpose (a step of the script that holds, a held "Test the
-- key") is counted as held ('runFresh').
spec :: forall m -> (Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadVault m, MonadUUID m, MonadIndexedDB m) => Spec
spec m = readsOnce Quiet $ do
  -- Every example runs on a page without the scripted provider's script
  -- ('runFresh'), and installs the one it needs.
  it "sends a selection, streams the answer, and makes its edit a change that Accept keeps and Ctrl+Z undoes" $ runFresh $ do
    script [[text "I will ", text "make it the very first.", replace "the first post" "the very first post", text " Done."]]
    ui <- openAssistant m
    _ <- perform (js_select 16 38)
    chip <- find ui ".assistant-scope .assistant-chip"
    chip `shouldHaveText` "line 3×"
    -- The effort starts at the default, medium. One chosen under the
    -- message goes with the message, and the settings keep their default.
    find ui ".assistant-effort" >>= (`getProperty` "value") >>= (`shouldBe` "medium")
    _ <- perform (js_choose (toJSText ".assistant-effort") (toJSText "high"))
    find ui ".assistant-effort" >>= (`getProperty` "value") >>= (`shouldBe` "high")
    send ui "Make it sound newer."
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "I will make it the very first. Done.")
    find ui ".assistant-made" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "Replaced")
    find ui ".assistant-message.from-user .assistant-chip" >>= (`shouldHaveText` "line 3")
    -- The page has the new text, shown as a change with what it replaced.
    find ui ".cm-wiki-inserted" >>= (`shouldHaveText` "the very first post")
    find ui ".cm-wiki-removed" >>= (`shouldHaveText` "the first post")
    markdown ui >>= (`shouldSatisfy` T.isInfixOf "This is the very first post of a blog")
    find ui ".assistant-pending" >>= (`shouldHaveText` "1 suggested change to accept or reject")
    find ui ".editor-pending-note" >>= (`shouldHaveText` "Saving accepts the suggested change.")
    -- What the model was sent: the reference first, then the selection
    -- with the text around it, and the request.
    [request] <- requests
    fieldText ["request", "system", "0", "text"] request `shouldSatisfy` maybe False (T.isPrefixOf "# Writing pages")
    fieldText ["request", "output_config", "effort"] request `shouldBe` Just "high"
    (\s -> (settingsOf Scripted s).effort) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Nothing)
    let user = fromMaybe "" (fieldText ["user"] request)
    user `shouldSatisfy` T.isInfixOf "<selection>\nThis is the first post\n</selection>"
    user `shouldSatisfy` T.isInfixOf "<before>\n# Hello, world\n\n\n</before>"
    user `shouldSatisfy` T.isInfixOf "<request>\nMake it sound newer.\n</request>"
    -- Accepted: the text stays, the change goes.
    find ui ".assistant-accept-all" >>= click
    length <$> findAll ui ".cm-wiki-inserted" `shouldReturn` 0
    length <$> findAll ui ".cm-wiki-removed" `shouldReturn` 0
    length <$> findAll ui ".assistant-pending" `shouldReturn` 0
    markdown ui >>= (`shouldSatisfy` T.isInfixOf "the very first post")
    -- And undoing goes back to before the edit, as any edit.
    editorText ui >>= click
    press "Control+z"
    markdown ui >>= (`shouldSatisfy` T.isInfixOf "This is the first post of a blog")

  it "shows a presentation's changes in its rows, opens a closed row it writes in without the focus, and accepts and rejects in a row, one history" $ runFresh $ do
    script [[replace "Second." "Second, better.", replace "Third." "Third, better.", text "Two changes."]]
    ui <- openDeckAssistant m
    openRowTitles ui `shouldReturn` ["Deck"]
    send ui "Polish."
    -- The rows the changes are in open, the focus left in the panel.
    openRowTitles ui `shouldReturn` ["Deck", "Two", "Three"]
    (findAll ui ".editor-slides .cm-wiki-inserted" >>= traverse textContent) `shouldReturn` ["Second, better.", "Third, better."]
    (findAll ui ".editor-slides .cm-wiki-removed" >>= traverse textContent) `shouldReturn` ["Second.", "Third."]
    length <$> findAll ui ".editor-slides .slide-row-body:focus-within" `shouldReturn` 0
    -- Rejected in its row: what it replaced is back, as a step Ctrl+Z
    -- takes back.
    find ui ".editor-slides > li:nth-child(3) .cm-wiki-change-reject" >>= click
    markdown ui >>= (`shouldSatisfy` T.isInfixOf "\n\nSecond.\n\n")
    -- Accepted in its row: the text stays, the marks go.
    find ui ".editor-slides > li:nth-child(4) .cm-wiki-change-accept" >>= click
    length <$> findAll ui ".editor-slides .cm-wiki-inserted" `shouldReturn` 0
    markdown ui >>= (`shouldSatisfy` T.isInfixOf "Third, better.")
    find ui ".editor-slides > li:nth-child(4) .cm-content" >>= click
    press "Control+z"
    markdown ui >>= (`shouldSatisfy` T.isInfixOf "Second, better.")

  it "shows a change across two of a presentation's rows in both, its controls where it ends" $ runFresh $ do
    script [[replace "Second.\n\n## Three\n\nThird." "Second and more.\n\n## Three\n\nThird and more.", text "Done."]]
    ui <- openDeckAssistant m
    send ui "Lengthen."
    openRowTitles ui `shouldReturn` ["Deck", "Two", "Three"]
    -- The change takes in the start of "Three": its rows are cut again
    -- after the pause, and then each shows its part.
    length <$> findAll ui ".editor-slides > li:nth-child(3) .cm-wiki-inserted" >>= (`shouldSatisfy` (> 0))
    length <$> findAll ui ".editor-slides > li:nth-child(4) .cm-wiki-inserted" >>= (`shouldSatisfy` (> 0))
    length <$> findAll ui ".editor-slides > li:nth-child(3) .cm-wiki-change-controls" `shouldReturn` 0
    length <$> findAll ui ".editor-slides > li:nth-child(4) .cm-wiki-change-controls" `shouldReturn` 1
    openRowTitles ui `shouldReturn` ["Deck", "Two", "Three"]
    find ui ".editor-slides > li:nth-child(4) .cm-wiki-change-reject" >>= click
    markdown ui >>= (`shouldSatisfy` T.isInfixOf "Second.\n\n## Three\n\nThird.")

  it "rejects a change from the change itself, putting back what it replaced, and tells the model so" $ runFresh $ do
    script [[replace "## Why a wiki" "## Why this is a wiki", text "Retitled."], [text "Noted."]]
    ui <- openAssistant m
    send ui "Change the heading."
    find ui ".cm-wiki-inserted" >>= (`shouldHaveText` "## Why this is a wiki")
    find ui ".cm-wiki-change-reject" >>= click
    length <$> findAll ui ".cm-wiki-inserted" `shouldReturn` 0
    markdown ui >>= (`shouldSatisfy` T.isInfixOf "\n## Why a wiki\n")
    markdown ui >>= (`shouldNotSatisfy'` T.isInfixOf "Why this is")
    -- The model is told, with the next message, that the user threw its
    -- change away, so that it does not look for it.
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Retitled.")
    send ui "And now?"
    length <$> requests `shouldReturn` 2
    [before, after] <- requests
    fromMaybe "" (fieldText ["user"] before) `shouldNotSatisfy'` T.isInfixOf "Since your last message"
    let told = fromMaybe "" (fieldText ["user"] after)
    told `shouldSatisfy` T.isInfixOf "Since your last message, the user decided on your changes"
    told `shouldSatisfy` T.isInfixOf "- Rejected (what it replaced is back): Replaced \8220## Why a wiki\8221 with \8220## Why this is a wiki\8221"

  it "makes two edits in one turn, one an insertion at the end, and Reject all takes both back" $ runFresh $ do
    script [[replace "spaces in other spaces" "spaces inside other spaces", insert "end" "after" "\n\nThat is all.\n", text "Two changes."]]
    (ui, original) <- openAssistantWith m
    send ui "Polish it."
    find ui ".assistant-pending" >>= (`shouldHaveText` "2 suggested changes to accept or reject")
    length <$> findAll ui ".assistant-made" `shouldReturn` 2
    markdown ui >>= (`shouldSatisfy` T.isSuffixOf "That is all.\n")
    -- Nothing was selected: the page went with the message.
    [request] <- requests
    fromMaybe "" (fieldText ["user"] request) `shouldSatisfy` T.isInfixOf "<page>\n# Hello, world"
    find ui ".assistant-reject-all" >>= click
    markdown ui `shouldReturn` original

  it "answers in Ask mode without changing the page: its tools are off, and an edit asked for anyway is refused" $ runFresh $ do
    script [[replace "## Why a wiki" "## Why", text "I would retitle it."]]
    (ui, original) <- openAssistantWith m
    -- Agent mode at first. The mode is chosen above the conversation, with
    -- the model and the effort, and the settings keep it.
    _ <- find ui ".assistant-head + .assistant-choices .assistant-effort"
    find ui ".assistant-mode-choice[data-mode='agent']" >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "true")
    find ui ".assistant-mode-choice[data-mode='ask']" >>= click
    find ui ".assistant-mode-choice[data-mode='ask']" >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "true")
    find ui ".assistant-mode-choice[data-mode='agent']" >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "false")
    (\s -> s.chatMode) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Ask)
    find ui ".assistant-input" >>= (`getProperty` "placeholder") >>= (`shouldBe` "Ask a question about the page")
    send ui "Is the heading good?"
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "I would retitle it.")
    find ui ".assistant-not-made" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "edits are off in Ask mode")
    -- Nothing in the page changed, and the model was told why.
    length <$> findAll ui ".cm-wiki-inserted" `shouldReturn` 0
    markdown ui `shouldReturn` original
    [answered] <- answers
    fieldBool "ok" answered `shouldBe` Just False
    fieldText ["text"] answered `shouldSatisfy` maybe False (T.isInfixOf "Ask mode")
    -- The request keeps its tools but lets the model call none, and the
    -- message says what the user wants.
    [request] <- requests
    fieldText ["request", "tool_choice", "type"] request `shouldBe` Just "none"
    at ["request", "tools"] request `shouldSatisfy` isJust
    fromMaybe "" (fieldText ["user"] request) `shouldSatisfy` T.isInfixOf "Ask mode"

  it "opens in the mode the settings keep, and back in Agent mode sends the tools on" $ runFresh $ do
    keep m (UserId "user-editor") (withMode Ask (chooseProvider Scripted defaultSettings))
    script [[text "Fine."]]
    ui <- openAssistantKept m
    find ui ".assistant-mode-choice[data-mode='ask']" >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "true")
    find ui ".assistant-mode-choice[data-mode='agent']" >>= click
    find ui ".assistant-mode-choice[data-mode='agent']" >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "true")
    (\s -> s.chatMode) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Agent)
    find ui ".assistant-input" >>= (`getProperty` "placeholder") >>= (`shouldBe` "Ask for a change, or a question about the page")
    send ui "Hello."
    length <$> requests `shouldReturn` 1
    [request] <- requests
    at ["request", "tool_choice"] request `shouldBe` Nothing
    fromMaybe "" (fieldText ["user"] request) `shouldNotSatisfy'` T.isInfixOf "Ask mode"

  it "keeps the text's selection in sight while the message box has the focus" $ runFresh $ do
    script []
    ui <- openAssistant m
    _ <- perform (js_select 16 38)
    -- The marks follow the focus when CodeMirror tells its plugins of the
    -- change, on a timer of its own that the program does not know of:
    -- each read waits for that first ('untilFocusTaken').
    find ui ".assistant-input" >>= focus
    untilFocusTaken ui False
    find ui ".cm-wiki-kept-selection" >>= (`shouldHaveText` "This is the first post")
    find ui ".assistant-scope .assistant-chip" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "line 3")
    -- Back in the text, the browser shows the selection itself.
    editorText ui >>= focus
    untilFocusTaken ui True
    length <$> findAll ui ".cm-wiki-kept-selection" `shouldReturn` 0
    find ui ".assistant-input" >>= focus
    untilFocusTaken ui False
    length <$> findAll ui ".cm-wiki-kept-selection" `shouldReturn` 1

  it "answers a replacement of text the page does not have with why, and the model goes on" $ runFresh $ do
    script [[replace "a sentence nowhere" "anything", text "Sorry, I could not find it."]]
    (ui, original) <- openAssistantWith m
    send ui "Fix it."
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Sorry, I could not find it.")
    find ui ".assistant-not-made" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "the page has no such text")
    [answered] <- answers
    fieldText ["text"] answered `shouldSatisfy` maybe False (T.isInfixOf "does not contain")
    fieldBool "ok" answered `shouldBe` Just False
    markdown ui `shouldReturn` original
    length <$> findAll ui ".cm-wiki-inserted" `shouldReturn` 0

  -- Send clicked twice before anything else runs, as a double click is
  -- when the page is busy: the panel decides that a turn has begun in the
  -- first click's own step, so the second finds the turn under way (the
  -- button under it is Stop by then). Deciding it after reading the clock
  -- on a thread of its own, both clicks found the panel idle, and each
  -- opened a conversation and sent the message.
  it "sends the message once for Send clicked twice at once" $ runFresh $ do
    script [[text "Once."], [text "Twice."]]
    ui <- openAssistant m
    find ui ".assistant-input" >>= (`typeText` "Hello.")
    settle
    perform (js_click_twice (toJSText ".assistant-send")) `shouldReturn` True
    length <$> requests `shouldReturn` 1
    length <$> findAll ui ".assistant-message.from-user" `shouldReturn` 1

  it "stops a turn with Stop, and keeps the change made by then" $ runFresh $ do
    script [[replace "## Why a wiki" "## Why", text "Working", hold, text "never"]]
    ui <- openAssistant m
    send ui "Go on."
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Working")
    -- The streaming text ends in a cursor, which goes when the message ends.
    _ <- find ui ".assistant-message.from-model .assistant-text .assistant-cursor"
    find ui ".assistant-stop" >>= click
    find ui ".assistant-stopped" >>= (`shouldHaveText` "Stopped.")
    length <$> findAll ui ".assistant-cursor" `shouldReturn` 0
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Working")
    find ui ".cm-wiki-inserted" >>= (`shouldHaveText` "## Why")
    _ <- find ui ".assistant-send"
    pass

  it "stops a turn when the panel is closed, and keeps the conversation" $ runFresh $ do
    script [[text "Thinking it over", hold, text "never"], [text "Again."]]
    ui <- openAssistant m
    send ui "Go on."
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Thinking it over")
    -- The provider's button again closes the panel; once more opens it.
    find ui scriptedButton >>= click
    find ui ".editor-assistant" >>= shouldBeHidden
    find ui scriptedButton >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "false")
    find ui scriptedButton >>= click
    find ui ".assistant-stopped" >>= (`shouldHaveText` "Stopped.")
    -- The conversation goes on where it was.
    send ui "Once more."
    length <$> findAll ui ".assistant-message.from-user" `shouldReturn` 2
    findAll ui ".assistant-message.from-model .assistant-text" >>= traverse textContent >>= (`shouldBe` ["Thinking it over", "Again."])

  it "shows Thinking with three dots until the first text, the seconds waited, and the thinking's summary, kept as Thought" $ runFresh $ do
    script [[thinking "Weighing the words.", hold, text "Here it is."]]
    ui <- openAssistant m
    send ui "Go on."
    find ui ".assistant-message.from-model .assistant-thinking" >>= textContent >>= (`shouldSatisfy` T.isPrefixOf "Thinking")
    length <$> findAll ui ".assistant-message.from-model .assistant-dots span" `shouldReturn` 3
    length <$> findAll ui ".assistant-message.from-model .assistant-text" `shouldReturn` 0
    -- The summary of the thinking, collapsed under the line; a click opens it.
    find ui "details.assistant-thinking .assistant-thinking-text" >>= (`shouldHaveText` "Weighing the words.")
    find ui "details.assistant-thinking" >>= (`getProperty` "open") >>= (`shouldBe` "false")
    find ui "details.assistant-thinking summary" >>= click
    find ui "details.assistant-thinking" >>= (`getProperty` "open") >>= (`shouldBe` "true")
    -- After a few seconds without anything from the model, the seconds
    -- waited, beside the dots. The seconds are the panel's ticker, a pause
    -- in 'H.delay' that the harness does not wait for: this read waits for
    -- the clock.
    waited <- eventuallyWithin 5000 $ find ui ".assistant-thinking .assistant-waited" >>= textContent
    waited `shouldSatisfy` T.isSuffixOf " s"
    -- The first text ends the wait: the line goes, and the summary stays
    -- at the top of the message as Thought.
    letGo
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Here it is.")
    length <$> findAll ui ".assistant-thinking" `shouldReturn` 0
    find ui ".assistant-thought-text" >>= (`shouldHaveText` "Weighing the words.")

  it "says the page is being edited while the model writes a tool call, and shows the edit's note once it is made" $ runFresh $ do
    script [[held (replace "## Why a wiki" "## Why"), text "Retitled."]]
    ui <- openAssistant m
    send ui "Retitle it."
    find ui ".assistant-message.from-model .assistant-status" >>= textContent >>= (`shouldSatisfy` T.isPrefixOf "Editing the page")
    length <$> findAll ui ".assistant-made" `shouldReturn` 0
    letGo
    find ui ".assistant-made" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "Replaced")
    length <$> findAll ui ".assistant-status" `shouldReturn` 0
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Retitled.")

  it "shows the time of each message, and how long a finished answer took and its tokens, and the conversation's" $ runFresh $ do
    script [[usage 1240 (Just 0) (Just 1200) 75, usage 1290 (Just 1200) (Just 0) 12, quiet 1200, text "Done."], [usage 1400 (Just 1290) (Just 0) 30, text "Again."]]
    ui <- openAssistant m
    send ui "Hello?"
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Done.")
    asked <- find ui ".assistant-message.from-user .assistant-time" >>= textContent
    asked `shouldSatisfy` (\t -> T.isInfixOf ":" t && T.any isDigit t)
    find ui ".assistant-message.from-model .assistant-time" >>= textContent >>= (`shouldBe` asked)
    find ui ".assistant-message.from-model .assistant-took" >>= textContent >>= (`shouldSatisfy` (`elem` ["1 s", "2 s", "3 s"]))
    -- The tokens of the answer's two requests, summed.
    find ui ".assistant-message.from-model .assistant-tokens" >>= (`shouldHaveText` "2,530 tokens in (1,200 from cache, 1,200 written to cache), 87 out")
    -- The conversation's, under the header: both answers summed, until "New".
    send ui "Once more?"
    find ui ".assistant-spent" >>= (`shouldHaveText` "This conversation: 3,930 tokens in (2,490 from cache, 1,200 written to cache), 117 out")
    find ui ".assistant-head .assistant-new" >>= click
    length <$> findAll ui ".assistant-spent" `shouldReturn` 0

  it "closes with Close in its header, and with Escape in the message box" $ runFresh $ do
    script []
    ui <- openAssistant m
    close <- find ui ".assistant-head .assistant-close"
    close `shouldHaveText` "Close"
    click close
    find ui ".editor-assistant" >>= shouldBeHidden
    find ui scriptedButton >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "false")
    find ui scriptedButton >>= click
    find ui ".editor-assistant" >>= shouldBeVisible
    find ui ".assistant-input" >>= focus
    press "Escape"
    find ui ".editor-assistant" >>= shouldBeHidden
    find ui scriptedButton >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "false")

  it "starts the chat's effort at the settings' default, and a change in the chat stays with the conversation" $ runFresh $ do
    script [[text "One."], [text "Two."]]
    keep m (UserId "user-editor") (withEffort Scripted "xhigh" (chooseProvider Scripted defaultSettings))
    ui <- openAssistantKept m
    find ui ".assistant-effort" >>= (`getProperty` "value") >>= (`shouldBe` "xhigh")
    send ui "First."
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "One.")
    find ui ".assistant-effort" >>= (`getAttribute` "disabled") >>= (`shouldBe` Nothing)
    _ <- perform (js_choose (toJSText ".assistant-effort") (toJSText "low"))
    find ui ".assistant-effort" >>= (`getProperty` "value") >>= (`shouldBe` "low")
    send ui "Second."
    length <$> requests `shouldReturn` 2
    [firstAsked, secondAsked] <- requests
    fieldText ["request", "output_config", "effort"] firstAsked `shouldBe` Just "xhigh"
    fieldText ["request", "output_config", "effort"] secondAsked `shouldBe` Just "low"
    -- The settings keep their default.
    (\s -> (settingsOf Scripted s).effort) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Just "xhigh")

  it "opens with a provider from its button, and switching starts a new conversation with the changes kept" $ runFresh $ do
    script [[replace "## Why a wiki" "## Why", text "Retitled."], [text "Claude here."]]
    keep m (UserId "user-editor") (withKey Anthropic (Just "sk-ant-test") (chooseProvider Scripted defaultSettings))
    ui <- openAssistantKept m
    find ui scriptedButton >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "true")
    -- A bubble for each provider with a key: Claude's, not ChatGPT's.
    find ui ".editor-provider[data-provider='anthropic']" >>= (`getAttribute` "title") >>= (`shouldBe` Just "Chat with Claude")
    length <$> findAll ui ".editor-provider[data-provider='openai']" `shouldReturn` 0
    send ui "Retitle it."
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Retitled.")
    -- Claude: the panel stays, its conversation ends; the change is still
    -- to decide.
    find ui ".editor-provider[data-provider='anthropic']" >>= click
    find ui ".assistant-notice" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "The next message starts a new one with Anthropic (Claude).")
    find ui ".editor-provider[data-provider='anthropic']" >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "true")
    find ui scriptedButton >>= (`getAttribute` "aria-pressed") >>= (`shouldBe` Just "false")
    (\s -> s.provider) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Anthropic)
    find ui ".cm-wiki-inserted" >>= (`shouldHaveText` "## Why")
    find ui ".assistant-pending" >>= (`shouldHaveText` "1 suggested change to accept or reject")
    -- Claude's models and efforts are offered at the top of the panel.
    findAll ui ".assistant-effort option" >>= traverse textContent >>= (`shouldBe` ["low", "medium", "high", "xhigh", "max"])
    find ui ".assistant-model-choice" >>= (`getProperty` "value") >>= (`shouldBe` "claude-opus-5-5")
    -- The next message goes to Claude, with its key.
    send ui "Hello?"
    length <$> requests `shouldReturn` 2
    [_, toClaude] <- requests
    fieldText ["provider"] toClaude `shouldBe` Just "anthropic"
    fieldText ["key"] toClaude `shouldBe` Just "sk-ant-test"

  -- "New" drops the chat: the next message opens another, which the
  -- scripted provider counts from one again, and which is told nothing of
  -- the changes the earlier chat's model made.
  it "starts a new conversation with New, disabled while the model works, and keeps the draft; and with /clear, /help sending nothing" $ runFresh $ do
    script [[replace "which is what makes this a blog" "which makes this a blog", text "One."], [text "Two.", hold], [text "Three."], [text "Four."]]
    ui <- openAssistant m
    send ui "First."
    _ <- find ui ".assistant-message.from-model .assistant-took"
    send ui "Second."
    findAll ui ".assistant-message.from-model .assistant-text" >>= traverse textContent >>= (`shouldBe` ["One.", "Two."])
    find ui ".assistant-head .assistant-new" >>= (`getAttribute` "disabled") >>= (`shouldSatisfy` isJust)
    find ui ".assistant-stop" >>= click
    _ <- find ui ".assistant-stopped"
    find ui ".assistant-head .assistant-new" >>= (`getAttribute` "disabled") >>= (`shouldBe` Nothing)
    -- The first chat's change, rejected now, would be told with its next
    -- message; the new chat's first message tells nothing of it.
    find ui ".assistant-reject-all" >>= click
    length <$> findAll ui ".cm-wiki-inserted" `shouldReturn` 0
    find ui ".assistant-input" >>= (`typeText` "Third.")
    find ui ".assistant-head .assistant-new" >>= click
    _ <- find ui ".assistant-empty"
    length <$> findAll ui ".assistant-message" `shouldReturn` 0
    find ui ".assistant-input" >>= (`getProperty` "value") >>= (`shouldBe` "Third.")
    find ui ".assistant-send" >>= click
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Three.")
    asked <- requests
    map (at ["conversation"]) asked `shouldBe` map (Just . Aeson.Number) [1, 2, 1]
    fromMaybe "" (fieldText ["user"] =<< lastMay asked) `shouldNotSatisfy'` T.isInfixOf "Since your last message"
    -- The page goes whole with a conversation's first message, and the
    -- second, after the model's edit, carries only what changed.
    let users = map (fromMaybe "" . fieldText ["user"]) asked
    map (T.isInfixOf "<page>\n# Hello, world") users `shouldBe` [True, False, True]
    map (T.isInfixOf "<changes>\n@@ ") users `shouldBe` [False, True, False]
    -- The commands are the panel's, and none is sent: /help lists them,
    -- and /clear starts a new conversation as "New" does.
    send ui "/help"
    length <$> findAll ui ".assistant-notice" `shouldReturn` 2
    send ui "/clear"
    _ <- find ui ".assistant-empty"
    find ui ".assistant-input" >>= (`getProperty` "value") >>= (`shouldBe` "")
    send ui "Four."
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Four.")
    map (at ["conversation"]) <$> requests >>= (`shouldBe` map (Just . Aeson.Number) [1, 2, 1, 1])

  -- A chat that could not be made (its script did not load) took no
  -- message, so the next message, to a new chat, carries the page again.
  it "sends the page whole again after a message whose chat could not be made" $ runFresh $ do
    unsafeIOToPageM $ do
      js_forget
      js_script (toJSText (decodeUtf8 (BSL.toStrict (encode (object ["turns" .= [[text "Hi."]], "makeFails" .= (1 :: Int)])))))
    ui <- openAssistant m
    send ui "First."
    _ <- find ui ".assistant-error"
    send ui "Second."
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Hi.")
    users <- map (fromMaybe "" . fieldText ["user"]) <$> requests
    map (T.isInfixOf "<page>\n# Hello, world") users `shouldBe` [True]

  it "shows a provider's error as it gave it, without anything like a key" $ runFresh $ do
    script [[failing "permission" 403 "not for this key: sk-ant-api03-abcdefgh1234"]]
    ui <- openAssistant m
    send ui "Hello?"
    shown <- find ui ".assistant-error" >>= textContent
    shown `shouldSatisfy` T.isInfixOf "The key may not do this."
    shown `shouldSatisfy` T.isInfixOf "(403)"
    shown `shouldNotSatisfy'` T.isInfixOf "abcdefgh1234"
    _ <- find ui ".assistant-send"
    pass

  it "asks Anthropic's API at a gateway with its key, and a refused key says to paste a new one, with a link to the settings" $ runFresh $ do
    script [[failing "authentication" 401 "token expired: sk-ant-api03-abcdefgh1234"]]
    keep m (UserId "user-editor") (withKey Anthropic (Just "gw-token") (withBaseUrl Anthropic gateway defaultSettings))
    (ui, _) <- startWith m (Just "user-editor") (EditPage (slugs ["blog"]) (slugs ["hello-world"]))
    _ <- editorText ui
    find ui ".editor-provider[data-provider='anthropic']" >>= click
    find ui ".assistant-using" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "claude-gateway.example.com")
    send ui "Hello?"
    length <$> requests `shouldReturn` 1
    [request] <- requests
    fieldText ["provider"] request `shouldBe` Just "anthropic"
    fieldText ["baseUrl"] request `shouldBe` Just gateway
    fieldText ["key"] request `shouldBe` Just "gw-token"
    refused <- find ui ".assistant-key-refused"
    textContent refused >>= (`shouldSatisfy` T.isInfixOf "claude-gateway.example.com refused the key: it has probably expired or been revoked. Paste a new one in the assistant's settings.")
    -- The provider's own words follow, smaller, without the key.
    detail <- findIn refused ".assistant-error-detail" >>= textContent
    detail `shouldSatisfy` T.isInfixOf "token expired"
    detail `shouldSatisfy` T.isInfixOf "(401)"
    detail `shouldNotSatisfy'` T.isInfixOf "abcdefgh1234"
    -- The link opens the settings, where the new key goes.
    settingsLink <- findIn refused "a.assistant-settings-open"
    textContent settingsLink >>= (`shouldSatisfy` T.isInfixOf "Open the assistant's settings")
    click settingsLink
    find ui ".assistant-settings h1" >>= (`shouldHaveText` "Writing assistant")

  it "offers the provider's own models, grouped, the first recommended the default, and asks the one chosen" $ runFresh $ do
    scriptWith [[text "Hello."]] (object ["scripted" .= scriptedModels])
    ui <- openAssistant m
    -- Asked for when the editor opened, and kept.
    findAll ui ".assistant-model-choice optgroup" >>= traverse (`getAttribute` "label") >>= (`shouldBe` [Just "Recommended", Just "All models"])
    findAll ui ".assistant-model-choice optgroup[label='Recommended'] option" >>= traverse textContent >>= (`shouldBe` ["Claude Opus 5.5", "Claude Sonnet 5.5"])
    findAll ui ".assistant-model-choice optgroup[label='All models'] option" >>= traverse textContent >>= (`shouldBe` ["Claude Opus 4.8", "Claude Haiku 4.5"])
    find ui ".assistant-model-choice" >>= (`getProperty` "value") >>= (`shouldBe` "claude-opus-5-5")
    (\s -> isJust (settingsOf Scripted s).fetched) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` True)
    _ <- perform (js_choose (toJSText ".assistant-model-choice") (toJSText "claude-opus-4-8"))
    (\s -> (settingsOf Scripted s).model) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Just (ModelName "claude-opus-4-8"))
    send ui "Hello?"
    length <$> requests `shouldReturn` 1
    [request] <- requests
    fieldText ["request", "model"] request `shouldBe` Just "claude-opus-4-8"

  it "shows one Assistant bubble to a user without a key, which opens the panel to say where keys go" $ runFresh $ do
    keep m (UserId "user-editor") defaultSettings
    (ui, _) <- startWith m (Just "user-editor") (EditPage (slugs ["blog"]) (slugs ["hello-world"]))
    _ <- editorText ui
    bubble <- find ui ".editor-provider[data-provider='assistant']"
    getAttribute bubble "title" >>= (`shouldBe` Just "Assistant")
    length <$> findAll ui ".editor-provider" `shouldReturn` 1
    click bubble
    find ui ".assistant-setup" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "There is no API key for Anthropic (Claude)")
    find ui ".assistant-setup a" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "Open the assistant's settings")

  it "dims a provider that cannot be reached, says so in the panel, and tries again" $ runFresh $ do
    let blocked = object ["error" .= object ["kind" .= ("connection" :: Text), "message" .= ("Failed to fetch" :: Text)]]
    scriptWith [[failing "connection" 0 "Failed to fetch"], [text "Back."]] (object ["anthropic" .= blocked])
    keep m (UserId "user-editor") (withKey Anthropic (Just "sk-ant-test") defaultSettings)
    (ui, _) <- startWith m (Just "user-editor") (EditPage (slugs ["blog"]) (slugs ["hello-world"]))
    _ <- editorText ui
    let claude = ".editor-provider[data-provider='anthropic']"
    find ui claude >>= (`getAttribute` "class") >>= (`shouldBe` Just "editor-provider unreachable")
    find ui claude >>= (`getAttribute` "title") >>= (`shouldBe` Just "Cannot reach Anthropic from this network")
    (\s -> (settingsOf Anthropic s).unreachable) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` True)
    -- It still opens, and the panel says why, with a way to try again,
    -- which finds it now.
    find ui claude >>= click
    find ui ".assistant-unreachable" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "Cannot reach Anthropic from this network.")
    setLists (object ["anthropic" .= scriptedModels])
    -- The check the opening made is over: the button is enabled again.
    find ui ".assistant-try-again" >>= (`getAttribute` "disabled") >>= (`shouldBe` Nothing)
    find ui ".assistant-try-again" >>= click
    length <$> findAll ui ".assistant-unreachable" `shouldReturn` 0
    find ui claude >>= (`getAttribute` "class") >>= (`shouldBe` Just "editor-provider")
    -- A message that gets no answer says it again; one that gets one, not.
    send ui "Hello?"
    find ui ".assistant-error" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "could not be reached")
    find ui claude >>= (`getAttribute` "class") >>= (`shouldBe` Just "editor-provider unreachable")
    send ui "Again?"
    find ui ".assistant-message.from-model .assistant-text" >>= (`shouldHaveText` "Back.")
    find ui claude >>= (`getAttribute` "class") >>= (`shouldBe` Just "editor-provider")

  it "asks OpenAI's API at another address, without a key" $ runFresh $ do
    scriptWith [[text "From the local server."]] (object ["openai" .= [object ["id" .= ("llama4:8b" :: Text), "created" .= (20 :: Int)], object ["id" .= ("nomic-embed-text" :: Text), "created" .= (10 :: Int)]]])
    keep m (UserId "user-editor") (chooseProvider OpenAI (withBaseUrl OpenAI "http://localhost:11434/v1" defaultSettings))
    (ui, _) <- startWith m (Just "user-editor") (EditPage (slugs ["blog"]) (slugs ["hello-world"]))
    _ <- editorText ui
    onMachine <- find ui ".editor-provider[data-provider='openai']"
    getAttribute onMachine "title" >>= (`shouldBe` Just "Chat through localhost:11434")
    click onMachine
    -- Its own models, every one, none of OpenAI's names.
    findAll ui ".assistant-model-choice optgroup[label='All models'] option" >>= traverse textContent >>= (`shouldBe` ["llama4:8b", "nomic-embed-text"])
    send ui "Hello?"
    length <$> requests `shouldReturn` 1
    [request] <- requests
    fieldText ["provider"] request `shouldBe` Just "openai"
    fieldText ["baseUrl"] request `shouldBe` Just "http://localhost:11434/v1"
    fieldText ["key"] request `shouldBe` Just ""
    fieldText ["model"] request `shouldBe` Just "llama4:8b"

  it "keeps a key for each user, forgets it, and tests it" $ runFresh $ do
    scriptWith [] (object ["anthropic" .= take 2 scriptedModels])
    keep m (UserId "user-editor") (withKey Anthropic Nothing defaultSettings)
    keep m (UserId "user-admin") (withKey Anthropic Nothing defaultSettings)
    (ui, _) <- startWith m (Just "user-editor") (UserSettings AssistantSection)
    find ui ".assistant-settings h1" >>= (`shouldHaveText` "Writing assistant")
    find ui ".assistant-intro" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "billed by its provider")
    find ui ".assistant-intro" >>= textContent >>= (`shouldSatisfy` T.isInfixOf ("Markdown reference, about " <> aboutTokens (T.length markdownReference) <> " of English text"))
    -- The test page is the machine's own: a secure context.
    length <$> findAll ui ".assistant-insecure" `shouldReturn` 0
    anthropic <- find ui ".assistant-provider-settings[data-provider='anthropic']"
    findIn anthropic ".secret-field-value" >>= (`typeText` "sk-ant-test-key")
    findIn anthropic ".secret-field-keep" >>= click
    findIn anthropic ".secret-field-set" >>= (`shouldHaveText` "Set")
    -- Its list of models, fetched with it, and fetched again on request.
    findIn anthropic ".assistant-listed" >>= (`shouldHaveText` "2 models fetched from Anthropic (Claude), 2 of them offered for a chat.")
    findAllIn anthropic ".assistant-model-choice optgroup[label='Recommended'] option" >>= traverse textContent >>= (`shouldBe` ["Claude Opus 5.5", "Claude Sonnet 5.5"])
    setLists (object ["anthropic" .= scriptedModels])
    findIn anthropic ".assistant-refresh" >>= click
    findIn anthropic ".assistant-listed" >>= (`shouldHaveText` "4 models fetched from Anthropic (Claude), 4 of them offered for a chat.")
    findAllIn anthropic ".assistant-model-choice optgroup[label='All models'] option" >>= traverse textContent >>= (`shouldBe` ["Claude Opus 4.8", "Claude Haiku 4.5"])
    -- Kept under the user's id, and only theirs.
    (\s -> (settingsOf Anthropic s).key) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Just (ApiKey "sk-ant-test-key"))
    (\s -> (settingsOf Anthropic s).key) <$> settingsFor m (UserId "user-admin") >>= (`shouldBe` Nothing)
    -- The page never shows a key once kept.
    outerHTML anthropic >>= (`shouldNotSatisfy'` T.isInfixOf "sk-ant-test-key")
    -- Forgotten, it is gone from the browser.
    findIn anthropic ".secret-field-forget" >>= click
    findIn anthropic ".secret-field-value" >>= (`getProperty` "value") >>= (`shouldBe` "")
    (\s -> (settingsOf Anthropic s).key) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Nothing)
    (\s -> (settingsOf Anthropic s).fetched) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Nothing)
    -- The scripted provider, chosen and tested: its script refuses, then
    -- accepts.
    find ui "input[name='assistant-provider'][value='scripted']" >>= click
    (\s -> s.provider) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Scripted)
    scripted <- find ui ".assistant-provider-settings[data-provider='scripted']"
    findIn scripted ".assistant-test" >>= click
    findIn scripted ".assistant-check-works" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "The key works")

  it "keeps the page's cap typed on the settings page, with about how many tokens it is, and refuses one out of bounds" $ runFresh $ do
    script []
    keep m (UserId "user-editor") (withKey Anthropic (Just "sk-ant-test") defaultSettings)
    (ui, _) <- startWith m (Just "user-editor") (UserSettings AssistantSection)
    field <- find ui ".assistant-page-cap"
    getProperty field "value" >>= (`shouldBe` "200000")
    find ui ".assistant-page-cap-estimate" >>= textContent >>= (`shouldSatisfy` T.isPrefixOf "About 57,000 tokens of English or Polish text.")
    -- Out of bounds: said as it is typed, and not kept.
    clear field
    typeText field "500"
    find ui ".assistant-page-cap-error" >>= (`shouldHaveText` "At least 1,000 characters.")
    press "Tab"
    (\s -> s.pageCap) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Nothing)
    -- Within them: the estimate follows the field, and the cap is kept.
    clear field
    typeText field "50000"
    find ui ".assistant-page-cap-estimate" >>= textContent >>= (`shouldSatisfy` T.isPrefixOf "About 14,000 tokens")
    press "Tab"
    (\s -> s.pageCap) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Just 50000)

  it "chooses each provider's default effort on the settings page, medium unless one is chosen" $ runFresh $ do
    scriptWith [] (object ["anthropic" .= take 2 scriptedModels])
    keep m (UserId "user-editor") (withKey Anthropic (Just "sk-ant-test") defaultSettings)
    (ui, _) <- startWith m (Just "user-editor") (UserSettings AssistantSection)
    anthropic <- find ui ".assistant-provider-settings[data-provider='anthropic']"
    findIn anthropic ".assistant-default-effort" >>= (`getProperty` "value") >>= (`shouldBe` "medium")
    findAllIn anthropic ".assistant-default-effort option" >>= traverse textContent >>= (`shouldBe` ["low", "medium (default)", "high", "xhigh", "max"])
    openai <- find ui ".assistant-provider-settings[data-provider='openai']"
    findAllIn openai ".assistant-default-effort option" >>= traverse textContent >>= (`shouldBe` ["minimal", "low", "medium (default)", "high"])
    let choose effort = do
          findIn anthropic ".assistant-default-effort" >>= (`getAttribute` "disabled") >>= (`shouldBe` Nothing)
          void (perform (js_choose (toJSText ".assistant-provider-settings[data-provider='anthropic'] .assistant-default-effort") (toJSText effort)))
    choose "high"
    (\s -> (settingsOf Anthropic s).effort) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Just "high")
    (\s -> (settingsOf OpenAI s).effort) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Nothing)
    -- The default chosen again is kept as none chosen.
    choose "medium"
    (\s -> (settingsOf Anthropic s).effort) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Nothing)

  it "chooses a gateway the server offers for Anthropic, fetches its models there, and says what a refused key and no connection mean" $ runFresh $ do
    scriptWith [] (object ["anthropic" .= take 2 scriptedModels])
    keep m (UserId "user-editor") (withKey Anthropic (Just "gw-token") defaultSettings)
    ui <- settingsOver m [corporateGateway, ollama]
    anthropic <- find ui ".assistant-provider-settings[data-provider='anthropic']"
    hint <- findIn anthropic ".assistant-service-hint" >>= textContent
    hint `shouldSatisfy` T.isInfixOf "(Administration, Server, The assistant's services)"
    findIn anthropic ".assistant-service" >>= (`getProperty` "value") >>= (`shouldBe` "")
    _ <- perform (js_choose (toJSText ".assistant-provider-settings[data-provider='anthropic'] .assistant-service") (toJSText gateway))
    (\s -> (settingsOf Anthropic s).baseUrl) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Just (Url gateway))
    -- The key was kept for Anthropic's own service: it is not sent to the
    -- gateway, and the settings say so.
    (\s -> (settingsOf Anthropic s).key) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Nothing)
    findIn anthropic ".assistant-key-elsewhere" >>= textContent >>= (`shouldSatisfy` T.isInfixOf ("is for another address: https://api.anthropic.com. Enter the key for " <> gateway))
    -- The other service's own list, fetched at once, without the key.
    findIn anthropic ".assistant-listed" >>= (`shouldHaveText` "2 models fetched from Anthropic (Claude), 2 of them offered for a chat.")
    findIn anthropic ".assistant-service" >>= (`getProperty` "value") >>= (`shouldBe` gateway)
    length <$> findAllIn anthropic ".assistant-insecure-base-url" `shouldReturn` 0
    -- A refused key, in the model list and in "Test the key", says what
    -- it probably means.
    let expired = "claude-gateway.example.com refused the key: it has probably expired or been revoked. Paste a new one in the assistant's settings."
    setLists (object ["anthropic" .= object ["error" .= object ["kind" .= ("authentication" :: Text), "status" .= (401 :: Int), "message" .= ("token expired" :: Text)]]])
    findIn anthropic ".assistant-refresh" >>= click
    findIn anthropic ".assistant-not-listed" >>= textContent >>= (`shouldSatisfy` T.isInfixOf expired)
    unsafeIOToPageM (js_check (toJSText (decodeUtf8 (BSL.toStrict (encode (object ["kind" .= ("authentication" :: Text), "status" .= (401 :: Int)])))))) >>= (`shouldBe` True)
    findIn anthropic ".assistant-test" >>= click
    findIn anthropic ".assistant-check-fails" >>= textContent >>= (`shouldSatisfy` T.isInfixOf expired)
    -- No connection at all names CORS and the administrator's list as causes.
    setLists (object ["anthropic" .= object ["error" .= object ["kind" .= ("connection" :: Text), "message" .= ("Failed to fetch" :: Text)]]])
    findIn anthropic ".assistant-refresh" >>= click
    unreachable <- findIn anthropic ".assistant-unreachable" >>= textContent
    unreachable `shouldSatisfy` T.isInfixOf "Cannot reach claude-gateway.example.com from this network"
    unreachable `shouldSatisfy` T.isInfixOf "The assistant's services"
    unmount ui
    serverStops

  it "offers the session's services under the provider whose API they speak, and the request goes to the one chosen" $ runFresh $ do
    scriptWith [] (object [])
    keep m (UserId "user-editor") (withKey OpenAI (Just "sk-proj") (withKey Anthropic (Just "gw-token") defaultSettings))
    ui <- settingsOver m [corporateGateway, ollama]
    let offered provider = findAll ui (".assistant-provider-settings[data-provider='" <> provider <> "'] .assistant-service option") >>= traverse textContent
    offered "anthropic" `shouldReturn` ["Anthropic's own", "Corporate gateway (" <> gateway <> ")"]
    offered "openai" `shouldReturn` ["OpenAI's own", "Ollama (http://localhost:11434/v1)"]
    -- The scripted provider has no service to choose.
    length <$> findAll ui ".assistant-provider-settings[data-provider='scripted'] .assistant-service" `shouldReturn` 0
    -- Chosen, the gateway is where "Test the key" goes; the provider's own
    -- again, the provider.
    let anthropic = ".assistant-provider-settings[data-provider='anthropic'] "
        test = do
          find ui (anthropic <> ".assistant-test") >>= (`getAttribute` "disabled") >>= (`shouldBe` Nothing)
          before <- length <$> checks
          find ui (anthropic <> ".assistant-test") >>= click
          length <$> checks `shouldReturn` (before + 1)
          fmap (fieldText ["baseUrl"]) . lastMay <$> checks
    _ <- perform (js_choose (toJSText (anthropic <> ".assistant-service")) (toJSText gateway))
    (\s -> (settingsOf Anthropic s).baseUrl) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Just (Url gateway))
    test `shouldReturn` Just (Just gateway)
    _ <- perform (js_choose (toJSText (anthropic <> ".assistant-service")) (toJSText ""))
    (\s -> (settingsOf Anthropic s).baseUrl) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Nothing)
    test `shouldReturn` Just Nothing
    unmount ui
    serverStops

  it "shows a kept address that no service offers as such, and replaces it with the service chosen" $ runFresh $ do
    scriptWith [] (object [])
    let retired = "https://old-gateway.example.com"
    keep m (UserId "user-editor") (withKey Anthropic (Just "gw-token") (withBaseUrl Anthropic retired defaultSettings))
    ui <- settingsOver m [corporateGateway]
    anthropic <- find ui ".assistant-provider-settings[data-provider='anthropic']"
    findIn anthropic ".assistant-service" >>= (`getProperty` "value") >>= (`shouldBe` retired)
    findIn anthropic ".assistant-service option:checked" >>= (`shouldHaveText` (retired <> " (no longer offered by this wiki)"))
    findIn anthropic ".assistant-service-stale" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "no longer among the services this wiki offers")
    _ <- perform (js_choose (toJSText ".assistant-provider-settings[data-provider='anthropic'] .assistant-service") (toJSText gateway))
    (\s -> (settingsOf Anthropic s).baseUrl) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Just (Url gateway))
    length <$> findAllIn anthropic ".assistant-service-stale" `shouldReturn` 0
    findAllIn anthropic ".assistant-service option" >>= traverse textContent >>= (`shouldBe` ["Anthropic's own", "Corporate gateway (" <> gateway <> ")"])
    unmount ui
    serverStops

  it "offers only the provider's own service in the demo, which has no server" $ runFresh $ do
    scriptWith [] (object [])
    keep m (UserId "user-editor") defaultSettings
    (ui, _) <- startWith m (Just "user-editor") (UserSettings AssistantSection)
    -- Once the settings are read.
    findAll ui ".assistant-provider-settings[data-provider='anthropic'] .assistant-service option" >>= traverse textContent >>= (`shouldBe` ["Anthropic's own"])
    findAll ui ".assistant-provider-settings[data-provider='openai'] .assistant-service option" >>= traverse textContent >>= (`shouldBe` ["OpenAI's own"])
    find ui ".assistant-provider-settings[data-provider='anthropic'] .assistant-service-hint" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "the only one this wiki offers")

  it "tests the connection to another address without a key, while none is kept" $ runFresh $ do
    scriptWith [] (object [])
    keep m (UserId "user-editor") (withBaseUrl Anthropic gateway defaultSettings)
    (ui, _) <- startWith m (Just "user-editor") (UserSettings AssistantSection)
    anthropic <- find ui ".assistant-provider-settings[data-provider='anthropic']"
    -- Nothing typed: the connection is tested without a key, and says so.
    test <- findIn anthropic ".assistant-test"
    textContent test >>= (`shouldBe` "Test the connection (no key)")
    click test
    findIn anthropic ".assistant-check-works" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "The connection works without a key")
    [checked] <- checks
    fieldText ["key"] checked `shouldBe` Just ""
    fieldText ["baseUrl"] checked `shouldBe` Just gateway

  it "tests a typed key before keeping it: a refused one is not kept and stays in the field, an accepted one is kept with its models, and Enter tests it" $ runFresh $ do
    scriptWith [] (object ["anthropic" .= take 2 scriptedModels])
    keep m (UserId "user-editor") (withBaseUrl Anthropic gateway defaultSettings)
    (ui, _) <- startWith m (Just "user-editor") (UserSettings AssistantSection)
    anthropic <- find ui ".assistant-provider-settings[data-provider='anthropic']"
    let refuse = unsafeIOToPageM (js_check (toJSText (decodeUtf8 (BSL.toStrict (encode (object ["kind" .= ("authentication" :: Text), "status" .= (401 :: Int), "message" .= ("token expired: gw-wrong" :: Text)]))))))
        accept = unsafeIOToPageM (js_check (toJSText "null"))
        keyOf = (\s -> (settingsOf Anthropic s).key) <$> settingsFor m (UserId "user-editor")
    -- A key the gateway refuses: the reason by the field, nothing kept,
    -- the key left in the field to be corrected.
    refuse >>= (`shouldBe` True)
    findIn anthropic ".secret-field-value" >>= (`typeText` "gw-wrong")
    findIn anthropic ".secret-field-keep" >>= click
    refused <- findIn anthropic ".assistant-check-fails" >>= textContent
    refused `shouldSatisfy` T.isInfixOf "claude-gateway.example.com refused the key: it has probably expired or been revoked."
    refused `shouldSatisfy` T.isInfixOf "(401)"
    -- The key checked is the one typed, and the provider's words do not show it.
    refused `shouldNotSatisfy'` T.isInfixOf "gw-wrong"
    (map (fieldText ["key"]) <$> checks) `shouldReturn` [Just "gw-wrong"]
    keyOf `shouldReturn` Nothing
    length <$> findAllIn anthropic ".secret-field-set" `shouldReturn` 0
    findIn anthropic ".secret-field-value" >>= (`getProperty` "value") >>= (`shouldBe` "gw-wrong")
    -- Once the settings have stored that the gateway answered.
    findIn anthropic ".secret-field-keep" >>= (`getAttribute` "disabled") >>= (`shouldBe` Nothing)
    -- The corrected key, submitted with Enter: kept, the field emptied,
    -- the models fetched with it.
    accept >>= (`shouldBe` True)
    field <- findIn anthropic ".secret-field-value"
    clear field
    typeText field "gw-token"
    press "Enter"
    findIn anthropic ".secret-field-set" >>= (`shouldHaveText` "Set")
    findIn anthropic ".assistant-check-kept" >>= (`shouldHaveText` "The key works and is kept.")
    (map (fieldText ["key"]) <$> checks) `shouldReturn` [Just "gw-wrong", Just "gw-token"]
    keyOf `shouldReturn` Just (ApiKey "gw-token")
    findIn anthropic ".assistant-listed" >>= (`shouldHaveText` "2 models fetched from Anthropic (Claude), 2 of them offered for a chat.")
    -- Forgotten, the field is empty: what was typed is not kept in the page.
    findIn anthropic ".secret-field-forget" >>= click
    findIn anthropic ".secret-field-value" >>= (`getProperty` "value") >>= (`shouldBe` "")

  it "disables the provider's inputs while a typed key is tested, and keeps the key tested at the address it was tested at" $ runFresh $ do
    scriptWith [] (object ["anthropic" .= take 2 scriptedModels])
    keep m (UserId "user-editor") (withBaseUrl Anthropic gateway defaultSettings)
    (ui, _) <- startWith m (Just "user-editor") (UserSettings AssistantSection)
    anthropic <- find ui ".assistant-provider-settings[data-provider='anthropic']"
    let settingsNow = settingsOf Anthropic <$> settingsFor m (UserId "user-editor")
    -- A gateway that answers only when the test lets the check go.
    unsafeIOToPageM js_hold_check >>= (`shouldBe` True)
    findIn anthropic ".secret-field-value" >>= (`typeText` "gw-token")
    findIn anthropic ".secret-field-keep" >>= click
    findIn anthropic ".secret-field-busy" >>= (`shouldHaveText` "Checking…")
    for_ [".assistant-service", ".secret-field-value", ".assistant-model", ".assistant-default-effort"] $ \selector ->
      findIn anthropic selector >>= (`getAttribute` "disabled") >>= (`shouldBe` Just "")
    -- The address cannot change before the answer: the key kept is the
    -- one tested, at the address it was tested at.
    letGo
    findIn anthropic ".secret-field-set" >>= (`shouldHaveText` "Set")
    (\ps -> ps.baseUrl) <$> settingsNow >>= (`shouldBe` Just (Url gateway))
    (\ps -> ps.key) <$> settingsNow >>= (`shouldBe` Just (ApiKey "gw-token"))
    (map (fieldText ["baseUrl"]) <$> checks) `shouldReturn` [Just gateway]

  it "refuses a typed key with which the service refuses its model list (a 401), and keeps nothing" $ runFresh $ do
    let refused = object ["error" .= object ["kind" .= ("authentication" :: Text), "status" .= (401 :: Int), "message" .= ("bad token" :: Text)]]
    scriptWith [] (object ["anthropic" .= refused])
    keep m (UserId "user-editor") (withBaseUrl Anthropic gateway defaultSettings)
    (ui, _) <- startWith m (Just "user-editor") (UserSettings AssistantSection)
    anthropic <- find ui ".assistant-provider-settings[data-provider='anthropic']"
    findIn anthropic ".secret-field-value" >>= (`typeText` "gw-wrong")
    findIn anthropic ".secret-field-keep" >>= click
    findIn anthropic ".assistant-check-fails" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "claude-gateway.example.com refused the key: it has probably expired or been revoked.")
    (\s -> (settingsOf Anthropic s).key) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Nothing)
    findIn anthropic ".secret-field-value" >>= (`getProperty` "value") >>= (`shouldBe` "gw-wrong")
    -- The list's refusal is enough: no message test was made.
    checks `shouldReturn` []

  it "keeps a typed key whose list comes and whose message test passes, with a model from the list, and shows the list" $ runFresh $ do
    scriptWith [] (object ["anthropic" .= take 2 scriptedModels])
    -- A model chosen earlier that the gateway does not list.
    keep m (UserId "user-editor") (withModel Anthropic "claude-retired-1" (withBaseUrl Anthropic gateway defaultSettings))
    (ui, _) <- startWith m (Just "user-editor") (UserSettings AssistantSection)
    anthropic <- find ui ".assistant-provider-settings[data-provider='anthropic']"
    findIn anthropic ".secret-field-value" >>= (`typeText` "gw-token")
    findIn anthropic ".secret-field-keep" >>= click
    findIn anthropic ".secret-field-set" >>= (`shouldHaveText` "Set")
    findIn anthropic ".assistant-check-kept" >>= (`shouldHaveText` "The key works and is kept.")
    findIn anthropic ".assistant-listed" >>= (`shouldHaveText` "2 models fetched from Anthropic (Claude), 2 of them offered for a chat.")
    -- Tested, and kept, with the list's first model, in place of the one
    -- the gateway does not have.
    (map (fieldText ["model"]) <$> checks) `shouldReturn` [Just "claude-opus-5-5"]
    kept <- settingsOf Anthropic <$> settingsFor m (UserId "user-editor")
    kept.key `shouldBe` Just (ApiKey "gw-token")
    kept.model `shouldBe` Just (ModelName "claude-opus-5-5")
    isJust kept.fetched `shouldBe` True
    findIn anthropic ".assistant-model-choice" >>= (`getProperty` "value") >>= (`shouldBe` "claude-opus-5-5")

  it "keeps nothing when the message test fails with the model, and keeps the key with another model chosen from the list" $ runFresh $ do
    scriptWith [] (object ["anthropic" .= take 2 scriptedModels])
    keep m (UserId "user-editor") (withBaseUrl Anthropic gateway defaultSettings)
    (ui, _) <- startWith m (Just "user-editor") (UserSettings AssistantSection)
    anthropic <- find ui ".assistant-provider-settings[data-provider='anthropic']"
    let fail404 = encode (object ["kind" .= ("not_found" :: Text), "status" .= (404 :: Int)])
        keyNow = (\s -> (settingsOf Anthropic s).key) <$> settingsFor m (UserId "user-editor")
    unsafeIOToPageM (js_check (toJSText (decodeUtf8 (BSL.toStrict fail404)))) >>= (`shouldBe` True)
    findIn anthropic ".secret-field-value" >>= (`typeText` "gw-token")
    findIn anthropic ".secret-field-keep" >>= click
    findIn anthropic ".assistant-check-fails" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "The provider has no such model")
    keyNow `shouldReturn` Nothing
    findIn anthropic ".secret-field-value" >>= (`getProperty` "value") >>= (`shouldBe` "gw-token")
    -- The list stays, to choose another model from.
    findIn anthropic ".assistant-listed" >>= (`shouldHaveText` "2 models fetched from Anthropic (Claude), 2 of them offered for a chat.")
    findIn anthropic ".assistant-model" >>= (`getAttribute` "disabled") >>= (`shouldBe` Nothing)
    _ <- perform (js_choose (toJSText ".assistant-provider-settings[data-provider='anthropic'] .assistant-model-choice") (toJSText "claude-sonnet-5-5"))
    (\s -> (settingsOf Anthropic s).model) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Just (ModelName "claude-sonnet-5-5"))
    -- The gateway has that one: pressed again, the key is kept with it.
    unsafeIOToPageM (js_check (toJSText "null")) >>= (`shouldBe` True)
    findIn anthropic ".secret-field-keep" >>= (`getAttribute` "disabled") >>= (`shouldBe` Nothing)
    findIn anthropic ".secret-field-keep" >>= click
    findIn anthropic ".secret-field-set" >>= (`shouldHaveText` "Set")
    (map (fieldText ["model"]) <$> checks) `shouldReturn` [Just "claude-opus-5-5", Just "claude-sonnet-5-5"]
    keyNow `shouldReturn` Just (ApiKey "gw-token")
    (\s -> (settingsOf Anthropic s).model) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Just (ModelName "claude-sonnet-5-5"))

  it "keeps a typed key at a gateway without a model list when the message test passes with the model chosen" $ runFresh $ do
    let missing = object ["error" .= object ["kind" .= ("not_found" :: Text), "status" .= (404 :: Int), "message" .= ("no such route" :: Text)]]
    scriptWith [] (object ["anthropic" .= missing])
    keep m (UserId "user-editor") (withBaseUrl Anthropic gateway defaultSettings)
    (ui, _) <- startWith m (Just "user-editor") (UserSettings AssistantSection)
    anthropic <- find ui ".assistant-provider-settings[data-provider='anthropic']"
    findIn anthropic ".secret-field-value" >>= (`typeText` "gw-token")
    findIn anthropic ".secret-field-keep" >>= click
    findIn anthropic ".secret-field-set" >>= (`shouldHaveText` "Set")
    findIn anthropic ".assistant-check-kept" >>= (`shouldHaveText` "The key works and is kept.")
    findIn anthropic ".assistant-not-listed" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "The list of models could not be fetched.")
    (map (fieldText ["model"]) <$> checks) `shouldReturn` [Just "claude-opus-5-5"]
    (\s -> (settingsOf Anthropic s).key) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Just (ApiKey "gw-token"))

  -- Codex's fourth round on #420: the field of the provider switched to,
  -- focused with an id typed and not yet kept, is removed when the server
  -- refuses the switch. The browser fires change on it as it goes, which
  -- was taken for an id typed for the provider restored.
  it "keeps an id typed for a provider whose switch the server refused out of the restored provider's model" $ runFresh $ do
    ui <- switchRefused m
    -- "Other…", and an id typed in its field, which keeps the focus.
    _ <- perform (js_choose (toJSText ".assistant-model-choice") (toJSText ""))
    find ui ".assistant-model-other" >>= (`typeText` "gpt-draft")
    refusedNow ui
    -- The scripted provider's model is the one it had, and no write of
    -- the options carried the id.
    (\s -> (settingsOf Scripted s).model) <$> settingsFor m (UserId "user-editor") >>= (`shouldBe` Just (ModelName "scripted-own"))
    writes <- filter (\r -> r.method == "PUT" && r.url == optionsAt) <$> askedNow
    length writes `shouldSatisfy` (>= 2)
    filter (\r -> "gpt-draft" `T.isInfixOf` r.body) writes `shouldBe` []
    unmount ui
    serverStops

  -- Codex's fifth round on #420: the field of another model's id, made
  -- again for the provider restored, moved the Effort control after it,
  -- and the focus on Effort went to the page's body.
  it "keeps the focus on the effort while the field of another model's id is made again for the provider restored" $ runFresh $ do
    ui <- switchRefused m
    _ <- perform (js_choose (toJSText ".assistant-model-choice") (toJSText ""))
    _ <- find ui ".assistant-model-other"
    find ui ".assistant-effort" >>= focus
    unsafeIOToPageM (js_has_focus (toJSText ".assistant-effort")) `shouldReturn` True
    refusedNow ui
    _ <- find ui ".assistant-model-other"
    unsafeIOToPageM (js_has_focus (toJSText ".assistant-effort")) `shouldReturn` True
    unmount ui
    serverStops

-- | The editor, as the demo's editor, over a server with no time limit on
-- a request ('holdingEnv'), with the panel open on the scripted provider;
-- then OpenAI's API at a server on this machine (which needs no key, so
-- it has a button) chosen, whose write of the options the server holds,
-- and refuses once it is let go ('refusedNow').
switchRefused
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadVault m, MonadUUID m, MonadIndexedDB m)
  => PageM s (Mounted s Shell.Query Void m)
switchRefused m = do
  scriptWith [] (object [])
  keep m (UserId "user-editor") (withModel Scripted "scripted-own" (withBaseUrl OpenAI "http://localhost:11434/v1" (chooseProvider Scripted defaultSettings)))
  ui <- serverOver m holdingEnv [] (EditPage (slugs ["blog"]) (slugs ["hello-world"]))
  _ <- editorText ui
  find ui scriptedButton >>= click
  find ui ".assistant-using" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "Scripted")
  unsafeIOToPageM (js_refuse_options (toJSText optionsAt))
  holdNext "PUT" optionsAt
  find ui ".editor-provider[data-provider='openai']" >>= click
  find ui ".assistant-using" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "localhost")
  pure ui

-- | Let the write held by 'switchRefused' go: the server refuses it, the
-- panel says why, and the scripted provider is the assistant's again.
refusedNow :: Mounted s q o n -> PageM s ()
refusedNow ui = do
  release
  find ui ".assistant-setup" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "A plugin's options are at most 64 KiB.")
  find ui ".assistant-using" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "Scripted")

-- | Where the assistant's options are written.
optionsAt :: Text
optionsAt = "api/v1/account/plugins/" <> assistantId.text <> "/options"

-- | The assistant's settings, as the demo's editor, over a server (the
-- test's own, in fetch's place) whose session offers these services of
-- the assistant. The test stops the server with 'serverStops'.
settingsOver
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m, MonadIndexedDB m)
  => [AssistantService]
  -> PageM s (Mounted s Shell.Query Void m)
settingsOver m services = do
  ui <- serverOver m (unsafeIOToPageM (newHttpEnv browserTransport)) services (UserSettings AssistantSection)
  _ <- find ui ".assistant-provider-settings[data-provider='anthropic'] .assistant-service"
  pure ui

-- | The shell at a route, as the demo's editor, over a server (the test's
-- own, in fetch's place) whose session offers these services of the
-- assistant, through the backend given, made once the server has
-- started. The test stops the server with 'serverStops'.
serverOver
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m, MonadIndexedDB m)
  => PageM s HttpEnv
  -> [AssistantService]
  -> Route
  -> PageM s (Mounted s Shell.Query Void m)
serverOver m backend services route = do
  serverStarts
  serveDemo
  me <- unsafeIOToPageM $ do
    wiki <- newMemWiki ((demoState demoNow) {M.current = Just (UserId "user-editor")})
    runMemWiki wiki session
  answerWith "GET" "api/v1/session" 200 SessionInfo {user = me.user, groups = me.groups, grants = me.grants, standing = SignedIn, providers = [], exports = [], boxes = [], homePage = me.homePage, mathMacros = Nothing, assistantServices = services, whatsNew = Nothing}
  servePlugins
  env <- backend
  unsafeIOToPageM (writeIORef optionsHere (Just (runTest (runHttpWiki env pluginsNow :: m (Either WikiError Plugins)))))
  startServerOver m env route

-- | The administration's services of the test's server: a gateway that
-- speaks Anthropic's API, and a server of Ollama that speaks OpenAI's.
corporateGateway, ollama :: AssistantService
corporateGateway = AssistantService {name = "Corporate gateway", baseUrl = Url gateway, api = AnthropicApi}
ollama = AssistantService {name = "Ollama", baseUrl = Url "http://localhost:11434/v1", api = OpenAiApi}

-- | The address of an organisation's gateway in front of Anthropic's API.
gateway :: Text
gateway = "https://claude-gateway.example.com"

-- | The editor on the demo's first post, as its author, with the scripted
-- provider chosen and the panel open; and the page's Markdown.
openAssistantWith
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadVault m, MonadUUID m)
  => PageM s (Mounted s Shell.Query Void m, Text)
openAssistantWith m = do
  keep m (UserId "user-editor") (chooseProvider Scripted defaultSettings)
  openAssistantKeptWith m

-- | The same with the settings kept as they are.
openAssistantKeptWith
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => PageM s (Mounted s Shell.Query Void m, Text)
openAssistantKeptWith m = do
  (ui, _) <- startWith m (Just "user-editor") (EditPage (slugs ["blog"]) (slugs ["hello-world"]))
  _ <- editorText ui
  original <- markdown ui
  find ui scriptedButton >>= click
  _ <- find ui ".assistant-input"
  find ui ".assistant-using" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "Scripted")
  pure (ui, original)

openAssistant
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadVault m, MonadUUID m)
  => PageM s (Mounted s Shell.Query Void m)
openAssistant m = fst <$> openAssistantWith m

openAssistantKept
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => PageM s (Mounted s Shell.Query Void m)
openAssistantKept m = fst <$> openAssistantKeptWith m

-- | The editor on the demo's first post made a presentation of four slides,
-- slide by slide, as its author, with the scripted provider chosen and the
-- panel open.
openDeckAssistant
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadVault m, MonadUUID m)
  => PageM s (Mounted s Shell.Query Void m)
openDeckAssistant m = do
  keep m (UserId "user-editor") (chooseProvider Scripted defaultSettings)
  (opener, wiki) <- startWith m (Just "user-editor") (Page (slugs ["blog"]) (slugs ["hello-world"]))
  unmount opener
  unsafeIOToPageM . runMemWiki wiki $ do
    blog <- either (panic . show) identity <$> getSpace (slugs ["blog"])
    hello <- either (panic . show) identity <$> getPage blog.id (slugs ["hello-world"])
    made <- either (panic . show) identity <$> setPageKind hello.id Kind.Presentation
    void (either (panic . show) identity <$> savePage made.id made.updatedAt "Deck" assistantDeck)
  ui <- startOn m wiki (EditPage (slugs ["blog"]) (slugs ["hello-world"]))
  _ <- editorText ui
  find ui scriptedButton >>= click
  _ <- find ui ".assistant-input"
  find ui ".assistant-using" >>= textContent >>= (`shouldSatisfy` T.isInfixOf "Scripted")
  pure ui

-- | The presentation the assistant edits slide by slide.
assistantDeck :: Text
assistantDeck = T.intercalate "\n" ["# Deck", "", "By me.", "", "## One", "", "First.", "", "## Two", "", "Second.", "", "## Three", "", "Third."]

-- | The titles of the open rows of a presentation's editor.
openRowTitles :: Mounted s q o n -> PageM s [Text]
openRowTitles ui = findAll ui ".editor-slides .slide-row.open .slide-row-title" >>= traverse textContent

-- | The scripted provider's button, which a test's page has.
scriptedButton :: Text
scriptedButton = ".editor-provider[data-provider='scripted']"

-- | Type a message, and send it.
send :: Mounted s q o n -> Text -> PageM s ()
send ui message = do
  find ui ".assistant-input" >>= (`typeText` message)
  find ui ".assistant-send" >>= click

-- | Keep settings for a user as the assistant kept them before plugins: a
-- record of this browser, sealed with a key of the assistant's own (L2).
-- The shell moves it to the plugin's places when it starts
-- ("Wiki.App.Assistant.Migrate"): the keys to the plugin's secrets, kept
-- in this browser in the demo, which has no vault; the rest to the
-- plugin's options, which the demo's backend keeps.
keep :: forall m -> (MonadBrowserTest m, MonadAssistant m, MonadVault m) => UserId -> Settings -> PageM s ()
keep m user settings = unsafeIOToPageM . runTest $ do
  -- What an example before this one on the page moved is gone: the keys
  -- in this browser and the cache of the lists.
  _ <- keepDeviceRecord (deviceSecretsSlot user) Nothing
  _ <- keepDeviceRecord (localSlot user assistantId) Nothing
  void (changeKeys user (const settings) :: m (Either Text Keys))

-- | The settings kept for a user, read once the program is quiet: the
-- keys among the assistant's secrets, what was learnt in its cache in
-- this browser, and the options as the backend the example started last
-- reads them ('MonadPlugins', 'optionsHere'): the demo's wiki, or the
-- test's server.
settingsFor :: forall m -> (MonadBrowserTest m, MonadAssistant m, MonadVault m) => UserId -> PageM s Settings
settingsFor m user =
  waitQuiet
    *> unsafeIOToPageM
      ( do
          let manifest = fromMaybe (panic "no assistant") (head (filter (\x -> x.id == assistantId) manifests))
          keys <- runTest (readSecrets user manifest :: m _)
          learnt <- runTest (loadLocal user assistantId :: m _)
          options <- readIORef optionsHere >>= maybe (pure Nothing) (fmap (either (const Nothing) (optionsFor assistantId)))
          pure (fromParts options (fromRight mempty keys) learnt)
      )

-- | Which plugins are on, with their options, as the backend the example
-- started last reads them for its reader: one page runs one example at a
-- time.
optionsHere :: IORef (Maybe (IO (Either WikiError Plugins)))
optionsHere = unsafePerformIO (newIORef Nothing)
{-# NOINLINE optionsHere #-}

-- | 'Mount.startWith', the wiki kept for 'settingsFor'.
startWith
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => Maybe Text
  -> Route
  -> PageM s (Mounted s Shell.Query Void m, IORef M.MemState)
startWith m who route = do
  (ui, wiki) <- Mount.startWith m who route
  unsafeIOToPageM (writeIORef optionsHere (Just (runMemWiki wiki pluginsNow)))
  pure (ui, wiki)

-- | 'Mount.startOn', the wiki kept for 'settingsFor'.
startOn
  :: forall m
  ->(Typeable m, MonadBrowserTest m, MonadBrowserDOM m, MonadIslands m, MonadAssistant m, MonadUUID m)
  => IORef M.MemState
  -> Route
  -> PageM s (Mounted s Shell.Query Void m)
startOn m wiki route = unsafeIOToPageM (writeIORef optionsHere (Just (runMemWiki wiki pluginsNow))) *> Mount.startOn m wiki route

-- | Run an example on a page without the scripted provider's script, and
-- leave the page without one. The script is a global of the page
-- (@globalThis.wikiAssistantScript@, set by 'script'), and one page runs
-- several examples, one after another: hspec-halogen gives the suite's
-- example number i to page i mod the number of pages. So an example that
-- set no script used the script of the example before it on its page, and
-- which example that is depends on the number of pages: at two pages it
-- was an example of this group, at eight the last example of the group
-- before, which sets none. Here an example that sets no script finds none,
-- whatever the number of pages.
--
-- The scripted provider's waits that the test holds ('hold', 'held', a
-- held check) are counted as held ('countHeld'), read from the script at
-- each look: a read waits for the program to be quiet, and a held turn
-- would otherwise keep it from being quiet until the deadline. An example
-- that starts the test's server ('settingsOver') counts the server's held
-- requests instead, and holds nothing of the script's.
runFresh :: (HasCallStack) => (forall s. PageM s a) -> IO a
runFresh test = js_forget >> (runPage (countHeld (unsafeIOToPageM js_holding) *> test) `finally` js_forget)

-- | Let go every wait of the scripted provider that the test holds.
letGo :: PageM s ()
letGo = perform js_let_go

-- | Install the scripted provider's script: the steps of each turn.
script :: [[Value]] -> PageM s ()
script turns = scriptWith turns (object [])

-- | The same, with the providers' lists of models, by provider.
scriptWith :: [[Value]] -> Value -> PageM s ()
scriptWith turns lists = unsafeIOToPageM $ do
  js_forget
  js_script (toJSText (decodeUtf8 (BSL.toStrict (encode (object ["turns" .= turns, "lists" .= lists])))))

-- | The providers' lists of models changed, the rest of the script kept.
setLists :: Value -> PageM s ()
setLists lists = void (unsafeIOToPageM (js_lists (toJSText (decodeUtf8 (BSL.toStrict (encode lists))))))

-- | A provider's list of models, as Anthropic's names them, newest first:
-- two recommended (Opus and Sonnet, newest of their families without a
-- date) and two others.
scriptedModels :: [Value]
scriptedModels =
  [ object ["id" .= i, "label" .= l, "created" .= t]
  | (i, l, t) <-
      [ ("claude-opus-5-5" :: Text, "Claude Opus 5.5" :: Text, 300 :: Int)
      , ("claude-sonnet-5-5", "Claude Sonnet 5.5", 250)
      , ("claude-opus-4-8", "Claude Opus 4.8", 200)
      , ("claude-haiku-4-5-20251001", "Claude Haiku 4.5", 100)
      ]
  ]

-- | What the scripted provider was sent, what its tools were answered,
-- and what the settings' tests checked with it, read once the program is
-- quiet: the provider is asked, and its tools answered, while the program
-- waits for a turn or a check.
requests, answers, checks :: PageM s [Value]
requests = waitQuiet *> unsafeIOToPageM (decoded <$> js_requests)
answers = waitQuiet *> unsafeIOToPageM (decoded <$> js_answers)
checks = waitQuiet *> unsafeIOToPageM (decoded <$> js_checks)

decoded :: JSText -> [Value]
decoded = fromMaybe [] . decodeStrict . encodeUtf8 . fromJSText

-- | Steps of a script.
text :: Text -> Value
text t = object ["text" .= t]

replace :: Text -> Text -> Value
replace old new = object ["tool" .= ("replace" :: Text), "input" .= object ["old_text" .= old, "new_text" .= new]]

insert :: Text -> Text -> Text -> Value
insert anchor place t = object ["tool" .= ("insert" :: Text), "input" .= object ["anchor" .= anchor, "where" .= place, "text" .= t]]

-- | A pause that lasts until the turn is stopped or the test lets it go
-- ('letGo'), with what came before it shown.
hold :: Value
hold = object ["hold" .= True]

-- | A summary of thinking, streamed.
thinking :: Text -> Value
thinking t = object ["thinking" .= t]

-- | The tokens of one request, as a provider's usage is told: the input,
-- the part read from the cache, the part written to it, the output.
usage :: Int -> Maybe Int -> Maybe Int -> Int -> Value
usage i c w o = object ["usage" .= object ["input" .= i, "cached" .= c, "written" .= w, "output" .= o]]

-- | A pause of so many milliseconds, before the next step.
quiet :: Int -> Value
quiet ms = object ["wait" .= ms]

-- | A tool call that the model writes until the test lets it go ('letGo'):
-- the call starts, and is made then.
held :: Value -> Value
held (Aeson.Object o) = Aeson.Object (o <> KeyMap.fromList [("hold", Aeson.Bool True)])
held other = other

failing :: Text -> Int -> Text -> Value
failing kind status message = object ["error" .= object ["kind" .= kind, "status" .= status, "message" .= message]]

-- | A text at a path into a JSON value, by keys and array indices.
fieldText :: [Text] -> Value -> Maybe Text
fieldText path v = case at path v of
  Just (Aeson.String t) -> Just t
  _ -> Nothing

fieldBool :: Text -> Value -> Maybe Bool
fieldBool name v = case at [name] v of
  Just (Aeson.Bool b) -> Just b
  _ -> Nothing

at :: [Text] -> Value -> Maybe Value
at [] v = Just v
at (k : ks) v = case v of
  Aeson.Object o -> Aeson.parseMaybe (Aeson..: Key.fromText k) o >>= at ks
  Aeson.Array a -> readMaybe k >>= \i -> (toList a `atMay` i) >>= at ks
  _ -> Nothing

shouldNotSatisfy' :: (Show a) => a -> (a -> Bool) -> PageM s ()
shouldNotSatisfy' x p = x `shouldSatisfy` (not . p)
