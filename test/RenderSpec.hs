module RenderSpec (tests) where

import Data.List (isInfixOf, isSuffixOf)
import Hutian.Ansi (darkenColour, rgb)
import qualified Hutian.Ansi as Ansi
import Hutian.Context (TurnContext (MainContext), askLabel, contextPath, subagentContext)
import Hutian.Editor (applyKey, cursorPosition, initialPrompt, setPromptText)
import Hutian.Highlight (highlightJsonText)
import Hutian.Key (Key (..))
import Hutian.Render
import Test.Tasty
import Test.Tasty.HUnit
import TestSupport (stripAnsi)

tests :: TestTree
tests =
  testGroup
    "render"
    [ testCase "term prompt puts the shell label on its own line" $ do
        let prompt = setPromptText "abc" initialPrompt
            (output, position) = promptRenderText ShellPrompt 0 80 prompt
        assertBool "shell label colour matches ask" (boldVibrantPink `isInfixOf` output)
        assertBool "label text" ("shell" `isInfixOf` output)
        assertBool "default colour resumes after the label" (resetSequence `isInfixOf` output)
        assertBool "label sits above the input" ("shell\nabc" `isInfixOf` stripAnsi output)
        position @?= cursorPosition 80 termLine prompt
        position @?= (1, 3)
    , testCase "llm prompt shows a bold pink ask label on its own line" $ do
        let prompt = setPromptText "hello" initialPrompt
            (output, position) = promptRenderText LlmPrompt 0 80 prompt
        assertBool "bold pink ask label" ((boldVibrantPink ++ "ask") `isInfixOf` output)
        assertBool "no shell label" (not ("shell" `isInfixOf` output))
        assertBool "label sits above the input" ("ask\nhello" `isInfixOf` stripAnsi output)
        position @?= cursorPosition 80 "ask\n" prompt
        position @?= (1, 5)
    , testCase "llm prompt highlights markdown while typing" $ do
        let source = "# Heading\nUse **bold** and `code`.\n- item"
            prompt = setPromptText source initialPrompt
            (output, position) = promptRenderText LlmPrompt 0 80 prompt
            stripped = stripAnsi output
        assertBool "heading style" ("\ESC[1;38;2;137;180;250m" `isInfixOf` output)
        assertBool "bold style" ("\ESC[1;38;2;249;226;175m" `isInfixOf` output)
        assertBool "code style" ("\ESC[38;2;166;227;161m" `isInfixOf` output)
        assertBool "list marker style" ("\ESC[1;38;2;250;179;135m" `isInfixOf` output)
        assertBool "preserves the markdown text" (all (`isInfixOf` stripped) (lines source))
        position @?= cursorPosition 80 "ask\n" prompt
        position @?= (3, 6)
    , testCase "llm prompt keeps markdown styles across a wrapped line" $ do
        let prompt = setPromptText "**bold words**" initialPrompt
            (output, _) = promptRenderText LlmPrompt 0 6 prompt
            boldStyle = "\ESC[1;38;2;249;226;175m"
            wrappedRows = [row | row <- lines output, " words" `isInfixOf` stripAnsi row]
        assertBool "expected a wrapped row" (not (null wrappedRows))
        assertBool "the wrapped row reopens the bold span" (any (boldStyle `isInfixOf`) wrappedRows)
    , testCase "a wrapped prompt row keeps its last character" $ do
        let prompt = setPromptText "abcdef" initialPrompt
            (output, _) = promptRenderText LlmPrompt 0 5 prompt
        assertBool
          "a full row is not cleared after its last character"
          (not ("abcde\ESC[K" `isInfixOf` output))
        assertBool "the full row ends at the newline" ("abcde\n" `isInfixOf` output)
    , testCase "the final erase happens before a full last row" $ do
        let prompt = applyKey KeyUp (setPromptText "x\nabcde" initialPrompt)
            (output, _) = promptRenderText LlmPrompt 0 5 prompt
        assertBool "the full last row is drawn" ("abcde" `isInfixOf` output)
        assertBool
          "nothing is erased after the full last row"
          (not ("abcde\ESC[0J" `isInfixOf` output))
    , testCase "llm prompt highlights fenced code while typing" $ do
        let source = "```\nmain = putStrLn \"hi\"\n```"
            prompt = setPromptText source initialPrompt
            (output, _) = promptRenderText LlmPrompt 0 80 prompt
        assertBool "fence style" ("\ESC[38;2;166;227;161m" `isInfixOf` output)
        assertBool "code style" ("\ESC[38;2;166;227;161m" `isInfixOf` output)
        assertBool "preserves the markdown text" (all (`isInfixOf` stripAnsi output) (lines source))
    , testCase "term prompt does not apply markdown highlighting" $ do
        let prompt = setPromptText "# not markdown" initialPrompt
            (output, _) = promptRenderText ShellPrompt 0 80 prompt
        assertBool "no heading style" (not ("\ESC[1;38;2;137;180;250m" `isInfixOf` output))
    , testCase "term prompt highlights shell input" $ do
        let prompt = setPromptText "if true; then echo \"hi\"; fi" initialPrompt
            (output, _) = promptRenderText ShellPrompt 0 80 prompt
        assertBool "expected a shell syntax style" ("\ESC[38;2;" `isInfixOf` output)
        assertBool
          "shell input keeps its text below the label"
          ("shell\nif true; then echo \"hi\"; fi" `isInfixOf` stripAnsi output)
    , testCase "tool prompt dims shell input" $ do
        let prompt = setPromptText "if true; then echo \"hi\"; fi" initialPrompt
            (output, _) = promptRenderText (ToolPrompt MainContext "shell") 0 80 prompt
        assertBool
          "tool input is gray"
          ((grayForeground ++ "if true; then echo \"hi\"; fi") `isInfixOf` output)
        assertBool
          "tool input keeps its text below the label"
          ("shell\nif true; then echo \"hi\"; fi" `isInfixOf` stripAnsi output)
    , testCase "prompt rendering uses no background colors" $ do
        let termPrompt = setPromptText "abc" initialPrompt
            (termOutput, _) = promptRenderText ShellPrompt 0 80 termPrompt
            llmPrompt = setPromptText "abc" initialPrompt
            (llmOutput, _) = promptRenderText LlmPrompt 0 80 llmPrompt
            toolPrompt = setPromptText "ls" initialPrompt
            (toolOutput, _) = promptRenderText (ToolPrompt MainContext "shell") 0 80 toolPrompt
        assertBool "term has no background" (not ("\ESC[48;" `isInfixOf` termOutput))
        assertBool "llm has no background" (not ("\ESC[48;" `isInfixOf` llmOutput))
        assertBool "tool has no background" (not ("\ESC[48;" `isInfixOf` toolOutput))
    , testCase "prompt rows are not padded with spaces" $ do
        let prompt = setPromptText "abc" initialPrompt
            (output, _) = promptRenderText ShellPrompt 0 80 prompt
        assertBool "no trailing space padding" (not ("abc " `isInfixOf` stripAnsi output))
        assertBool "erases the rest of the line instead" ("\ESC[K" `isInfixOf` output)
    , testCase "llm prompt rows are not padded with spaces" $ do
        let prompt = setPromptText "hello" initialPrompt
            (output, _) = promptRenderText LlmPrompt 0 80 prompt
        assertBool "no trailing space padding" (not ("hello " `isInfixOf` output))
        assertBool "erases the rest of the line instead" ("hello\ESC[K" `isInfixOf` output)
    , testCase "prompt clears below the rendered rows" $ do
        let prompt = setPromptText "abc" initialPrompt
            (output, _) = promptRenderText ShellPrompt 0 80 prompt
        assertBool "clears below the prompt" ("\ESC[0J" `isInfixOf` output)
    , testCase "rendering moves up by the previous cursor row" $ do
        let prompt = setPromptText "abc" initialPrompt
            (output, _) = promptRenderText ShellPrompt 2 80 prompt
        assertBool "cursor up sequence" ("\ESC[2A" `isInfixOf` output)
    , testCase "moveCursorText emits relative movement" $ do
        moveCursorText (3, 0) (1, 4) @?= "\ESC[2A\r\ESC[4C"
        moveCursorText (1, 0) (3, 2) @?= "\ESC[2B\r\ESC[2C"
        moveCursorText (2, 0) (2, 0) @?= "\r"
        moveCursorText (2, 0) (2, 1) @?= "\r\ESC[1C"
    , testCase "startPromptText clears the line" $
        startPromptText @?= "\ESC[K"
    , testCase "tool prompts use the dim teal on its own line" $ do
        let prompt = setPromptText "ls" initialPrompt
            (output, position) = promptRenderText (ToolPrompt MainContext "shell") 0 80 prompt
        assertBool "dim teal prefix" ((dimTealForeground ++ "shell") `isInfixOf` output)
        assertBool "label text" ("shell" `isInfixOf` output)
        assertBool "label sits above the command" ("shell\nls" `isInfixOf` stripAnsi output)
        position @?= cursorPosition 80 toolLine prompt
        position @?= (1, 2)
    , testCase "toolPromptTextIn MainContext renders a dim command" $ do
        let output = toolPromptTextIn MainContext "shell" 80 "echo hi"
        assertBool "dim teal prefix" ((dimTealForeground ++ "shell") `isInfixOf` output)
        assertBool "label text" ("shell" `isInfixOf` output)
        assertBool "command text" ("echo hi" `isInfixOf` stripAnsi output)
        assertBool "command is gray" ((grayForeground ++ "echo hi") `isInfixOf` output)
        assertBool "label sits above the command" ("shell\necho hi" `isInfixOf` stripAnsi output)
        assertBool "resets colors" (resetSequence `isInfixOf` output)
    , testCase "tool data prompts use JSON syntax highlighting" $ do
        let output =
              toolTextPromptTextIn
                MainContext
                "mcp.demo.search"
                80
                "{\"query\":\"haskell\"}"
        assertBool "dim teal prefix" ((dimTealForeground ++ "mcp.demo.search") `isInfixOf` output)
        assertBool
          "arguments sit below the label"
          ("mcp.demo.search\n{\"query\":\"haskell\"}" `isInfixOf` stripAnsi output)
        assertBool "json syntax style" ("\ESC[38;2;" `isInfixOf` output)
    , testCase "toolLabelTextIn MainContext labels commandless tool calls" $
        toolLabelTextIn MainContext "jobs" @?= dimTealForeground ++ "jobs" ++ reset
    , testCase "subagent prompts use dim blue and a gray task" $ do
        let output = subagentPromptText "cheap" 80 "summarize the page"
        assertBool "dim blue prefix" ((dimBlueForeground ++ "cheap") `isInfixOf` output)
        assertBool
          "the task is gray"
          ((grayForeground ++ "summarize the page") `isInfixOf` output)
        assertBool
          "task sits below the label"
          ("cheap\nsummarize the page" `isInfixOf` stripAnsi output)
        let prompt = setPromptText "work" initialPrompt
            (rendered, position) = promptRenderText (SubagentPrompt "cheap") 0 80 prompt
        assertBool "dim blue prefix" ((dimBlueForeground ++ "cheap") `isInfixOf` rendered)
        assertBool "work is gray" ((grayForeground ++ "work") `isInfixOf` rendered)
        assertBool "label sits above the work" ("cheap\nwork" `isInfixOf` stripAnsi rendered)
        position @?= cursorPosition 80 "cheap\n" prompt
    , testCase "subagent tool prompts use blue labels with dim inputs" $ do
        let promptOutput = toolPromptTextIn (subagentContext MainContext "cheap") "shell" 80 "ls"
        assertBool "dim blue prefix" ((dimBlueForeground ++ "cheap.shell") `isInfixOf` promptOutput)
        assertBool "dim input" ((grayForeground ++ "ls" ++ reset) `isInfixOf` promptOutput)
        assertBool "no teal prefix" (not ((boldTeal ++ "cheap.shell") `isInfixOf` promptOutput))
        toolLabelTextIn (subagentContext MainContext "cheap") "jobs"
          @?= dimBlueForeground ++ "cheap.jobs" ++ reset
        outputForegroundIn (subagentContext MainContext "cheap") ToolOutput @?= dimBlueForeground
        outputLabelTextIn (subagentContext MainContext "cheap") "shell" ToolOutput
          @?= dimBlueForeground ++ "cheap.shell.output" ++ reset
    , testCase "subagent MCP tool arguments are dim and highlighted" $ do
        let output =
              toolTextPromptTextIn
                (subagentContext MainContext "cheap")
                "mcp.demo.search"
                80
                "{\"query\":\"haskell\"}"
        assertBool
          "dim input"
          ((dimBlueForeground ++ "cheap.mcp.demo.search") `isInfixOf` output)
        assertBool "json syntax style" ("\ESC[38;2;" `isInfixOf` output)
        assertBool
          "subagent output does not keep the teal"
          (outputForegroundIn (subagentContext MainContext "cheap") ToolOutput /= dimTealForeground)
    , testCase "toolPromptTextIn MainContext resets before the final newline" $ do
        let output = toolPromptTextIn MainContext "shell" 80 "echo hi"
            (beforeNewline, afterNewline) = splitLastNewline output
        assertBool
          "reset must come before the newline"
          (resetSequence `isSuffixOf` beforeNewline)
        assertBool
          "nothing after the newline may change colors"
          (not ("\ESC" `isInfixOf` afterNewline))
    , testCase "multiline toolPromptTextIn MainContext resets before the final newline" $ do
        let output = toolPromptTextIn MainContext "shell" 80 "echo one\necho two"
            (beforeNewline, afterNewline) = splitLastNewline output
        assertBool
          "reset must come before the newline"
          (resetSequence `isSuffixOf` beforeNewline)
        assertBool
          "nothing after the final newline may change colors"
          (not ("\ESC" `isInfixOf` afterNewline))
    , testCase "output labels are dimmed versions of the mode colours" $ do
        outputForegroundIn MainContext TermOutput @?= "\ESC[1;38;2;153;12;88m"
        outputForegroundIn MainContext ToolOutput @?= "\ESC[1;38;2;0;153;120m"
        outputLabelTextIn MainContext "shell" TermOutput
          @?= outputForegroundIn MainContext TermOutput ++ "shell.output" ++ reset
        outputLabelTextIn MainContext "webfetch" ToolOutput
          @?= outputForegroundIn MainContext ToolOutput ++ "webfetch.output" ++ reset
        outputBlockLabelTextIn MainContext ToolOutput "mcp.demo.search.handler"
          @?= dimTealForeground ++ "mcp.demo.search.handler" ++ reset
        outputBlockLabelTextIn (subagentContext MainContext "cheap") ToolOutput "mcp.demo.search.handler"
          @?= dimBlueForeground ++ "mcp.demo.search.handler" ++ reset
        assertBool
          "shell and tool labels differ"
          (outputForegroundIn MainContext TermOutput /= outputForegroundIn MainContext ToolOutput)
    , testCase "agent input labels mirror the top-level ask label" $ do
        askLabel MainContext @?= "ask"
        askLabel (subagentContext MainContext "cheap") @?= "cheap.ask"
        askLabel (subagentContext (subagentContext MainContext "foo") "bar")
          @?= "foo.bar.ask"
    , testCase "context names cannot inject terminal controls" $ do
        let context = subagentContext MainContext "bad\nname\ESC[31m"
        askLabel context @?= "bad name [31m.ask"
        answerLabelText context
          @?= dimBlueForeground ++ "bad name [31m.answer" ++ reset
        contextPath context @?= ["bad name [31m"]
    , testCase "reasoning, answer, and tool labels are dim blue for a subagent" $ do
        reasoningLabelText MainContext @?= dimTealForeground ++ "think" ++ reset
        reasoningLabelText (subagentContext MainContext "cheap")
          @?= dimBlueForeground ++ "cheap.think" ++ reset
        answerLabelText MainContext @?= boldTeal ++ "answer" ++ reset
        answerLabelText (subagentContext MainContext "cheap")
          @?= dimBlueForeground ++ "cheap.answer" ++ reset
        reasoningLabelText (subagentContext (subagentContext MainContext "foo") "bar")
          @?= dimBlueForeground ++ "foo.bar.think" ++ reset
        answerLabelText (subagentContext (subagentContext MainContext "foo") "bar")
          @?= dimBlueForeground ++ "foo.bar.answer" ++ reset
    , testCase "system prompts use the turn palette and keep the text" $ do
        let mainOutput = systemPromptText MainContext "system rules\n"
            subagentOutput =
              systemPromptText (subagentContext MainContext "cheap") "subagent rules\n"
        assertBool
          "dim teal main label"
          ((dimTealForeground ++ "system" ++ reset) `isInfixOf` mainOutput)
        assertBool
          "dim blue subagent label"
          ((dimBlueForeground ++ "cheap.system" ++ reset) `isInfixOf` subagentOutput)
        assertBool
          "dim main text"
          ((grayForeground ++ "system rules\n" ++ reset) `isInfixOf` mainOutput)
        assertBool
          "dim subagent text"
          ((grayForeground ++ "subagent rules\n" ++ reset) `isInfixOf` subagentOutput)
        systemPromptText MainContext "" @?= ""
    , testCase "tool definitions use the turn palette and highlight the JSON" $ do
        let source = "[\n  {\"name\": \"shell\"}\n]"
            mainOutput = toolsPromptText MainContext source
            subagentOutput =
              toolsPromptText (subagentContext MainContext "cheap") "[]"
        assertBool
          "dim teal main label"
          ((dimTealForeground ++ "tools" ++ reset) `isInfixOf` mainOutput)
        assertBool
          "dim blue subagent label"
          ((dimBlueForeground ++ "cheap.tools" ++ reset) `isInfixOf` subagentOutput)
        assertBool
          "the exact JSON is kept"
          (source `isInfixOf` stripAnsi mainOutput)
        assertBool
          "the body uses JSON highlighting"
          (("\n" ++ highlightJsonText source ++ reset) `isInfixOf` mainOutput)
        toolsPromptText MainContext "" @?= ""
    , testCase "grayOutputText wraps terminal output and resets" $
        grayOutputText True "hello"
          @?= grayForeground ++ "hello" ++ reset
    , testCase "grayOutputText leaves non-terminal output unchanged" $
        grayOutputText False "hello" @?= "hello"
    , testCase "grayOutputText leaves empty output unchanged" $
        grayOutputText True "" @?= ""
    , testCase "trailingNewline terminates non-empty output once" $ do
        trailingNewline "" @?= ""
        trailingNewline "hello" @?= "hello\n"
        trailingNewline "hello\n" @?= "hello\n"
    , testCase "darkenColour scales RGB channels" $ do
        darkenColour 0.6 (rgb 255 20 147) @?= rgb 153 12 88
        darkenColour 1 (rgb 1 2 3) @?= rgb 1 2 3
    , testCase "darkenStyle scales colours but keeps attributes" $
        Ansi.styleCode
          (Ansi.darkenStyle 0.6 (Ansi.bold <> Ansi.foreground (rgb 255 20 147)))
          @?= Ansi.styleCode
            (Ansi.bold <> Ansi.foreground (rgb 153 12 88))
    , testCase "user cursor is pink and steady" $
        cursorStyleText UserCursor @?= "\ESC]12;#FF1493\a\ESC[2 q"
    , testCase "responding cursor is teal and steady" $
        cursorStyleText RespondingCursor @?= "\ESC]12;#00FFC8\a\ESC[2 q"
    , testCase "a subagent cursor is blue and steady" $
        cursorStyleText SubagentCursor @?= "\ESC]12;#0099FF\a\ESC[2 q"
    , testCase "cursor styles nest and restore the parent" $ do
        popCursorStyle [] @?= (UserCursor, [])
        let mainStack = pushCursorStyle RespondingCursor []
            nested = pushCursorStyle SubagentCursor mainStack
        popCursorStyle mainStack @?= (UserCursor, [])
        popCursorStyle nested @?= (RespondingCursor, mainStack)
    , testCase "cursor blink uses visibility sequences" $ do
        hideCursorText @?= "\ESC[?25l"
        showCursorText @?= "\ESC[?25h"
    , testCase "resetCursorText restores the default cursor" $
        resetCursorText @?= "\ESC[?25h\ESC]112\a\ESC[0 q"
    ]

termLine :: String
termLine = "shell\n"

toolLine :: String
toolLine = "shell\n"

resetSequence :: String
resetSequence = "\ESC[0m"

splitLastNewline :: String -> (String, String)
splitLastNewline text =
  case break (== '\n') (reverse text) of
    (afterNewline, '\n' : beforeNewline) -> (reverse beforeNewline, reverse afterNewline)
    _ -> (text, "")
