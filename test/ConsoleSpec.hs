module ConsoleSpec (tests) where

import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Hutian.Console
  ( consoleWriteErrorLine
  , consoleWriteGrayLine
  , consoleWriteLine
  , consoleWriteHandlerPromptIn
  , consoleWriteSubagentPrompt
  , consoleWriteToolDefinitions
  , printOutputLabelIn
  , supportsColor
  , withGrayOutput
  )
import Hutian.Context (TurnContext (MainContext))
import Hutian.Highlight (highlightJsonText)
import Hutian.Render
  ( OutputKind (..)
  , ToolApproval (..)
  , approvalDecisionText
  , approvalForKey
  , approvePromptText
  , boldRed
  , boldVibrantPink
  , dimBlueForeground
  , dimTealForeground
  , grayForeground
  , reset
  )
import System.Console.ANSI (clearFromCursorToScreenEndCode, cursorUpCode)
import Test.Tasty
import Test.Tasty.HUnit
import TestSupport (stripAnsi, withPseudoTerminalOutput)

tests :: TestTree
tests =
  testGroup
    "console"
    [ testCase "color is enabled only for a terminal unless disabled" $ do
        supportsColor False Nothing Nothing @?= False
        supportsColor True (Just "xterm-256color") Nothing @?= True
        supportsColor True (Just "dumb") Nothing @?= False
        supportsColor True (Just "xterm") (Just "1") @?= False
        supportsColor True (Just "xterm") (Just "") @?= True
    , testCase "approval accepts only y and n" $ do
        approvalForKey 'y' @?= Just ToolApproved
        approvalForKey 'Y' @?= Just ToolApproved
        approvalForKey 'n' @?= Just ToolDenied
        approvalForKey 'N' @?= Just ToolDenied
    , testCase "other keys are ignored instead of denying" $
        mapM_
          (\key -> approvalForKey key @?= Nothing)
          ['a', 'q', ' ', '\n', '\ESC']
    , testCase "Ctrl+C aborts instead of denying" $
        approvalForKey '\ETX' @?= Just ToolAborted
    , testCase "approval prompt puts the label and choices on separate lines" $ do
        approvePromptText
          @?= boldVibrantPink ++ "approve" ++ reset ++ "\n[y] Yes\n[n] No\n"
        assertBool "Yes should be on its own line" ("\n[y] Yes\n" `isInfixOf` approvePromptText)
        assertBool "No should be on its own line" ("\n[n] No\n" `isInfixOf` approvePromptText)
    , testCase "a decision replaces both option lines" $ do
        approvalDecisionText "Yes"
          @?= cursorUpCode 2 ++ "\r" ++ clearFromCursorToScreenEndCode ++ "Yes\n"
        assertBool "a negative decision ends with No" ("No\n" `isSuffixOf` approvalDecisionText "No")
    , testCase "a gray line is written as one complete escape sequence" $
        withPseudoTerminalOutput $ \readOutput -> do
          withGrayOutput (consoleWriteLine "job 1 started")
          output <- readOutput
          output @?= grayForeground ++ "job 1 started\r\n" ++ reset
    , testCase "a job start notice prints only the job line" $
        withPseudoTerminalOutput $ \readOutput -> do
          consoleWriteGrayLine "job 1 started"
          output <- readOutput
          output @?= grayForeground ++ "job 1 started" ++ reset ++ "\r\n"
          stripAnsi output @?= "job 1 started\r\n"
          assertBool
            "the colour sequence must not leak into the text"
            (not ("38;2;153;153;153m" `isInfixOf` stripAnsi output))
          assertBool
            "the job line must appear exactly once"
            (countOccurrences "job 1 started" output == 1)
    , testCase "gray lines neutralize terminal escape sequences" $
        withPseudoTerminalOutput $ \readOutput -> do
          consoleWriteGrayLine "job\ESC[2J started"
          output <- readOutput
          stripAnsi output @?= "job [2J started\r\n"
    , testCase "error lines are bold red on a terminal" $
        withPseudoTerminalOutput $ \readOutput -> do
          consoleWriteErrorLine "tool error"
          output <- readOutput
          output @?= boldRed ++ "tool error" ++ reset ++ "\r\n"
    , testCase "tool definitions print as the JSON sent with the request" $
        withPseudoTerminalOutput $ \readOutput -> do
          let definitions =
                "[{\"type\":\"function\",\"function\":{\"name\":\"shell\"}},"
                  ++ "{\"type\":\"function\",\"function\":{\"name\":\"jobs\"}}]"
          consoleWriteToolDefinitions MainContext definitions
          output <- readOutput
          let plain = filter (/= '\r') (stripAnsi output)
          assertBool "tools label" ("tools\n" `isInfixOf` plain)
          assertBool
            "the exact JSON follows the label"
            (("tools\n" ++ definitions) `isInfixOf` plain)
          assertBool
            "the body uses JSON highlighting"
            ((highlightJsonText definitions ++ reset) `isInfixOf` output)
    , testCase "a subagent prompt keeps the task's line structure" $
        withPseudoTerminalOutput $ \readOutput -> do
          consoleWriteSubagentPrompt "cheap.ask" "line one\nline two"
          output <- readOutput
          let plain = filter (/= '\r') (stripAnsi output)
          assertBool
            "the label sits above the task"
            ("cheap.ask\nline one\nline two" `isInfixOf` plain)
          assertBool
            "the label is dim blue"
            ((dimBlueForeground ++ "cheap.ask" ++ reset) `isInfixOf` output)
          assertBool
            "the task is gray"
            ((grayForeground ++ "line one") `isInfixOf` output)
    , testCase "a result prompt uses the tool-output style" $
        withPseudoTerminalOutput $ \readOutput -> do
          consoleWriteHandlerPromptIn
            MainContext
            "mcp.demo.search.handler.ask"
            True
            "Tool: mcp.demo.search\nResult:\nFound results\n"
          output <- readOutput
          let plain = filter (/= '\r') (stripAnsi output)
          assertBool
            "the label sits above the prompt"
            ("mcp.demo.search.handler.ask\nTool: mcp.demo.search" `isInfixOf` plain)
          assertBool
            "the label uses the dim tool-output colour"
            ((dimTealForeground ++ "mcp.demo.search.handler.ask" ++ reset) `isInfixOf` output)
          assertBool
            "the prompt body is gray"
            ((grayForeground ++ "Tool: mcp.demo.search") `isInfixOf` output)
    , testCase "a result prompt hides its body when output is label-only" $
        withPseudoTerminalOutput $ \readOutput -> do
          consoleWriteHandlerPromptIn
            MainContext
            "mcp.demo.search.handler.ask"
            False
            "Tool: mcp.demo.search\nResult:\nFound results\n"
          output <- readOutput
          filter (/= '\r') (stripAnsi output) @?= "mcp.demo.search.handler.ask\n"
    , testCase "output labels neutralize terminal escape sequences" $
        withPseudoTerminalOutput $ \readOutput -> do
          printOutputLabelIn MainContext "mcp\ESC[2J.demo" ToolOutput
          output <- readOutput
          stripAnsi output @?= "mcp [2J.demo.output\r\n"
    , testCase "an empty tool catalog prints no tools block" $
        withPseudoTerminalOutput $ \readOutput -> do
          consoleWriteToolDefinitions MainContext ""
          output <- readOutput
          output @?= ""
    ]

countOccurrences :: String -> String -> Int
countOccurrences needle = go
  where
    go "" = 0
    go haystack
      | needle `isPrefixOf` haystack = 1 + go (drop (length needle) haystack)
      | otherwise = go (drop 1 haystack)

