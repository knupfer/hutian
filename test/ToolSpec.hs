{-# LANGUAGE OverloadedStrings #-}

module ToolSpec (tests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
  ( modifyMVar
  , newEmptyMVar
  , newMVar
  , putMVar
  , readMVar
  , tryPutMVar
  )
import Control.Exception (AsyncException (ThreadKilled), throwIO)
import Control.Monad (void, when)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (dropWhileEnd, elemIndex, isInfixOf, isPrefixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Hutian.Conversation
  ( Conversation
  , ConversationEntry (..)
  , ToolCall (..)
  , abortToolCalls
  , abortedToolMessage
  , emptyConversation
  )
import Hutian.Jobs
  ( defaultJobOutputLines
  , defaultJobWaitSeconds
  , lineCount
  , maxJobOutputLines
  , maxJobWaitSeconds
  , waitSeconds
  )
import Hutian.Image (ImageAttachment (..))
import Hutian.Jobs.Runtime (withJobRuntime)
import Hutian.Json (jsonText)
import Hutian.Output (Output (..), OutputEvent (..), interactiveOutput, silentOutput)
import Hutian.Context (TurnContext (..))
import Hutian.Interrupt (newInterruptFlag, setInterrupt)
import Hutian.Render (ToolApproval (..))
import Hutian.Policy (ToolPolicy (..))
import Hutian.Shell (capturedOutputText)
import Hutian.Tool
import Hutian.Tool.Catalog
  ( McpServer (..)
  , McpTool (..)
  , ToolCatalog
  , toolCatalog
  , withMcpServers
  )
import Hutian.Tool.Config
  ( AgentConfig (..)
  , HandlerConfigs (..)
  , McpServerConfig (..)
  , SubagentConfig (..)
  , ToolConfig (..)
  , defaultToolConfig
  )
import Hutian.Tool.Exec (ToolRuntime (..), runToolCallsWith)
import Hutian.Transcript (TranscriptEvent (..))
import Hutian.Transcript.Recorder (closeTranscript, openTranscript)
import Hutian.Verbosity (Verbosity (..))
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit
import TestSupport
  ( stripAnsi
  , testJobId
  , testToolRuntime
  , withPseudoTerminalOutput
  , withStaticHttpServer
  , withTemporaryDirectory
  )

tests :: TestTree
tests =
  testGroup
    "tool"
    [ testCase "allowed policies run a valid shell command" $
        planShell ToolAllow shellCall @?= PlanExecute RunNow (RunShell Foreground "ls -la")
    , testCase "ask policies request approval for a valid command" $
        planShell ToolAsk shellCall @?= PlanExecute AskUser (RunShell Foreground "ls -la")
    , testCase "allowed policies start a background command" $
        planShell ToolAllow backgroundCall
          @?= PlanExecute RunNow (RunShell Background "sleep 10")
    , testCase "ask policies request approval for a background command" $
        planShell ToolAsk backgroundCall
          @?= PlanExecute AskUser (RunShell Background "sleep 10")
    , testCase "deny policies refuse every shell tool without reaching the shell" $ do
        planShell ToolDeny shellCall
          @?= PlanRefuse "tool error: the model shell tools are disabled"
        planShell ToolDeny backgroundCall
          @?= PlanRefuse "tool error: the model shell tools are disabled"
        planShell ToolDeny jobsCall
          @?= PlanRefuse "tool error: the model shell tools are disabled"
    , testCase "job reads run without approval and kill asks in ask mode" $ do
        planShell ToolAsk jobsCall @?= PlanExecute RunNow ListJobs
        planShell ToolAsk (jobOutputCall 2 "{\"job_id\":2}")
          @?= PlanExecute RunNow (ReadJobOutput (testJobId 2) defaultJobOutputLines defaultJobWaitSeconds)
        planShell ToolAsk (jobKillCall 3 "{\"job_id\":3}")
          @?= PlanExecute AskUser (KillJob (testJobId 3))
    , testCase "job output accepts an explicit line count" $
        planShell
          ToolAllow
          (jobOutputCall 2 "{\"job_id\":2,\"lines\":20}")
          @?= PlanExecute RunNow (ReadJobOutput (testJobId 2) (lineCount 20) defaultJobWaitSeconds)
    , testCase "job ids must be positive integers" $ do
        planShell ToolAllow (jobOutputCall 0 "{\"job_id\":0}")
          @?= PlanRefuse "tool error: job_id must be a positive integer"
        planShell ToolAllow (jobKillCall 1 "{\"job_id\":-1}")
          @?= PlanRefuse "tool error: job_id must be a positive integer"
        planShell ToolAllow (jobKillCall 1 "{\"job_id\":\"1\"}")
          @?= PlanRefuse "tool error: job_id must be a positive integer"
    , testCase "a missing job id is refused" $
        planShell ToolAllow (jobKillCall 1 "{}")
          @?= PlanRefuse "tool error: missing integer argument: job_id"
    , testCase "job output accepts an explicit wait" $ do
        planShell
          ToolAllow
          (jobOutputCall 2 "{\"job_id\":2,\"wait_seconds\":5}")
          @?= PlanExecute
            RunNow
            (ReadJobOutput (testJobId 2) defaultJobOutputLines (waitSeconds 5))
        planShell
          ToolAllow
          (jobOutputCall 2 "{\"job_id\":2,\"wait_seconds\":-1}")
          @?= PlanExecute
            RunNow
            (ReadJobOutput (testJobId 2) defaultJobOutputLines (waitSeconds 0))
        planShell
          ToolAllow
          (jobOutputCall 2 "{\"job_id\":2,\"wait_seconds\":99}")
          @?= PlanExecute
            RunNow
            (ReadJobOutput (testJobId 2) defaultJobOutputLines (waitSeconds maxJobWaitSeconds))
        planShell
          ToolAllow
          (jobOutputCall 2 "{\"job_id\":2,\"wait_seconds\":\"5\"}")
          @?= PlanRefuse "tool error: wait_seconds must be an integer"
    , testCase "job output line counts are clamped" $ do
        planShell
          ToolAllow
          (jobOutputCall 1 "{\"job_id\":1,\"lines\":0}")
          @?= PlanExecute RunNow (ReadJobOutput (testJobId 1) (lineCount 0) defaultJobWaitSeconds)
        planShell
          ToolAllow
          (jobOutputCall 1 ("{\"job_id\":1,\"lines\":" ++ show (maxJobOutputLines + 1) ++ "}"))
          @?= PlanExecute RunNow (ReadJobOutput (testJobId 1) (lineCount maxJobOutputLines) defaultJobWaitSeconds)
    , testCase "a non-integer line count is refused" $
        planShell
          ToolAllow
          (jobOutputCall 1 "{\"job_id\":1,\"lines\":\"10\"}")
          @?= PlanRefuse "tool error: lines must be an integer"
    , testCase "unknown tools are refused" $
        planShell
          ToolAllow
          (ToolCall "call-1" "other" "{\"command\":\"ls\"}")
          @?= PlanRefuse "tool error: unknown tool: other"
    , testCase "malformed arguments are refused" $
        planShell ToolAllow (ToolCall "call-1" "shell" "not-json")
          @?= PlanRefuse "tool error: tool arguments are not a JSON object"
    , testCase "a missing command argument is refused" $
        planShell ToolAllow (ToolCall "call-1" "shell" "{}")
          @?= PlanRefuse "tool error: missing string argument: command"
    , testCase "empty and whitespace-only commands are refused" $ do
        planShell ToolAllow (ToolCall "call-1" "shell" "{\"command\":\"\"}")
          @?= PlanRefuse "tool error: the shell command is empty"
        planShell ToolAllow (ToolCall "call-1" "shell" "{\"command\":\"  \\n\\t\"}")
          @?= PlanRefuse "tool error: the shell command is empty"
    , testCase "empty background commands are refused" $
        planShell ToolAllow (ToolCall "call-1" "shell_background" "{\"command\":\" \"}")
          @?= PlanRefuse "tool error: the shell command is empty"
    , testCase "command text is preserved exactly" $
        planShell
          ToolAllow
          (ToolCall "call-1" "shell" "{\"command\":\"  printf 'hi'  \"}")
          @?= PlanExecute RunNow (RunShell Foreground "  printf 'hi'  ")
    , testCase "tool definitions describe every advertised tool" $
        map toolNameOf (toolDefinitionsFor (shellCatalog ToolAllow))
          @?= ["shell", "shell_background", "jobs", "job_output", "job_kill"]
    , testCase "the job output description states the applied line limits" $
        assertBool
          "expected the plain numeric limits"
          ("defaults to 50 and is capped at 500" `isInfixOf` show (toolDefinitionsFor (shellCatalog ToolAllow)))
    , testCase "configured tools are advertised together" $
        map toolNameOf (toolDefinitionsFor configuredTools)
          @?= [ "shell"
              , "shell_background"
              , "jobs"
              , "job_output"
              , "job_kill"
              , "webfetch"
              , "cheap"
              ]
    , testCase "webfetch is advertised when only webfetch is enabled" $
        map
          toolNameOf
          (toolDefinitionsFor (toolCatalog (defaultToolConfig {toolWebfetch = ToolAllow})))
          @?= ["webfetch"]
    , testCase "the tools block carries the JSON array sent to the model" $ do
        let definitions = toolDefinitionsText configuredTools
        assertBool
          "a JSON array"
          ("[{" `isPrefixOf` definitions && "}]" `isSuffixOf` definitions)
        assertBool
          "the shell definition"
          ("\"name\":\"shell\"" `isInfixOf` definitions)
        assertBool
          "the subagent definition uses its configured description"
          ( "\"name\":\"cheap\"" `isInfixOf` definitions
              && "Summarize pages when current information is needed." `isInfixOf` definitions
          )
        assertBool
          "no rendered summary lines"
          (not ("# shell(" `isInfixOf` definitions))
    , testCase "an empty catalog has no tools block" $
        toolDefinitionsText (toolCatalog defaultToolConfig) @?= ""
    , testCase "webfetch plans follow the configured policy" $ do
        planToolWith
          (toolCatalog (defaultToolConfig {toolWebfetch = ToolAllow}))
          webfetchCall
          @?= PlanExecute RunNow (FetchUrl "https://example.test/page")
        planToolWith
          (toolCatalog (defaultToolConfig {toolWebfetch = ToolAsk}))
          webfetchCall
          @?= PlanExecute AskUser (FetchUrl "https://example.test/page")
        planToolWith (toolCatalog defaultToolConfig) webfetchCall
          @?= PlanRefuse "tool error: the model webfetch tool is disabled"
    , testCase "webfetch rejects non-http URLs" $
        planToolWith
          (toolCatalog (defaultToolConfig {toolWebfetch = ToolAllow}))
          (ToolCall "call-1" "webfetch" "{\"url\":\"file:///etc/passwd\"}")
          @?= PlanRefuse "tool error: only http and https URLs are supported"
    , testCase "view_image is advertised and plans follow the configured policy" $ do
        let call = ToolCall "call-1" "view_image" "{\"path\":\"shot.png\"}"
        map
          toolNameOf
          (toolDefinitionsFor (toolCatalog (defaultToolConfig {toolImage = ToolAllow})))
          @?= ["view_image"]
        planToolWith (toolCatalog (defaultToolConfig {toolImage = ToolAllow})) call
          @?= PlanExecute RunNow (ViewImage "shot.png")
        planToolWith (toolCatalog (defaultToolConfig {toolImage = ToolAsk})) call
          @?= PlanExecute AskUser (ViewImage "shot.png")
        planToolWith (toolCatalog defaultToolConfig) call
          @?= PlanRefuse "tool error: the model view_image tool is disabled"
    , testCase "view_image rejects an empty path" $
        planToolWith
          (toolCatalog (defaultToolConfig {toolImage = ToolAllow}))
          (ToolCall "call-1" "view_image" "{\"path\":\"  \"}")
          @?= PlanRefuse "tool error: the image path is empty"
    , testCase "subagent plans resolve the per-subagent tool name" $ do
        planToolWith configuredTools subagentCall
          @?= PlanExecute RunNow (RunSubagent cheapAgent "summarize this")
        planToolWith
          configuredTools
          (ToolCall "call-1" "missing" "{\"prompt\":\"hi\"}")
          @?= PlanRefuse "tool error: unknown tool: missing"
        planToolWith
          configuredTools
          (ToolCall "call-1" "cheap" "{\"prompt\":\"  \"}")
          @?= PlanRefuse "tool error: the subagent prompt is empty"
        planToolWith (toolCatalog defaultToolConfig) subagentCall
          @?= PlanRefuse "tool error: unknown tool: cheap"
    , testCase "MCP tools are namespaced and planned with validated arguments" $ do
        map toolNameOf (toolDefinitionsFor mcpToolsConfig)
          @?= ["mcp__demo__search"]
        planToolWith mcpToolsConfig mcpCall
          @?= PlanExecute RunNow (CallMcp demoServer demoSearch (object ["query" .= ("haskell" :: String)]))
        planToolWith
          (mcpToolsWith ToolAsk)
          mcpCall
          @?= PlanExecute AskUser (CallMcp (demoServer {mcpServerConfig = demoServerConfig {mcpServerPolicy = ToolAsk}}) demoSearch (object ["query" .= ("haskell" :: String)]))
        planToolWith
          (mcpToolsWith ToolDeny)
          mcpCall
          @?= PlanRefuse "tool error: the MCP server demo is disabled"
        planToolWith mcpToolsConfig (ToolCall "call-1" "mcp__demo__search" "not-json")
          @?= PlanRefuse "tool error: the MCP tool arguments are not valid JSON"
        planToolWith mcpToolsConfig (ToolCall "call-1" "mcp__demo__search" "[]")
          @?= PlanRefuse "tool error: the MCP tool arguments must be a JSON object"
        planToolWith mcpToolsConfig (ToolCall "call-1" "mcp__demo__search" "")
          @?= PlanExecute RunNow (CallMcp demoServer demoSearch (object []))
    , testCase "MCP arguments keep non-ASCII text when displayed" $
        jsonText (object ["path" .= ("R\225quira" :: String)])
          @?= "{\"path\":\"R\225quira\"}"
    , testCase "MCP tool definitions use only the tool description" $ do
        let definitions =
              LBS8.unpack (Aeson.encode (toolDefinitionsFor mcpToolsConfig))
        assertBool
          "namespaced tool"
          ("\"name\":\"mcp__demo__search\"" `isInfixOf` definitions)
        assertBool
          "no separate server line"
          (not ("MCP server:" `isInfixOf` definitions))
    , testCase "each subagent is advertised as its own tool" $ do
        let definitions =
              LBS8.unpack (Aeson.encode (toolDefinitionsFor configuredTools))
        assertBool
          "the per-subagent tool name"
          ("\"name\":\"cheap\"" `isInfixOf` definitions)
        assertBool
          "the configured description"
          ("Summarize pages when current information is needed." `isInfixOf` definitions)
        assertBool
          "the prompt argument"
          ("\"prompt\"" `isInfixOf` definitions)
        assertBool
          "no aggregated catalogue"
          (not ("Configured subagents" `isInfixOf` definitions))
    , testCase "aborting tool calls records a result for every call" $
        abortToolCalls
          emptyConversation
          [shellCall, ToolCall "call-2" "jobs" "{}"]
          @?= [ ToolResultEntry "call-1" abortedToolMessage
              , ToolResultEntry "call-2" abortedToolMessage
              ]
    , testCase "tool output keeps stdout and stderr order" $
        withTemporaryDirectory "hutian-tool-output" $ \directory ->
          withJobRuntime directory directory $ \jobs ->
            withPseudoTerminalOutput $ \readOutput -> do
              runtime <- testToolRuntime directory jobs Nothing interactiveOutput
              _ <-
                runToolCallsWith
                  runtime
                  (shellCatalog ToolAllow)
                  emptyConversation
                  [ ToolCall
                      "call-1"
                      "shell"
                      "{\"command\":\"printf out; sleep 0.1; printf err >&2\"}"
                  ]
              output <- readOutput
              let plain = stripAnsi output
              assertBool
                "stdout and stderr keep the order the command wrote them"
                ("outerr\r\n" `isInfixOf` plain)
    , testCase "view_image attaches a file to the conversation" $
        withTemporaryDirectory "hutian-view-image" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            BS.writeFile (directory </> "shot.png") pngBytes
            runtime <- testToolRuntime directory jobs Nothing silentOutput
            (status, conversation) <-
              runToolCallsWith
                runtime
                (toolCatalog (defaultToolConfig {toolImage = ToolAllow}))
                emptyConversation
                [ToolCall "call-1" "view_image" "{\"path\":\"shot.png\"}"]
            status @?= ToolsCompleted
            case conversation of
              [ToolResultEntry "call-1" text, UserImagesEntry "" [image]] -> do
                assertBool
                  "the tool result names the image"
                  ("[image: shot.png" `isInfixOf` text)
                imageAttachmentName image @?= "shot.png"
                imageAttachmentMime image @?= "image/png"
                imageAttachmentBytes image @?= pngBytes
              other -> assertFailure ("unexpected conversation: " ++ show other)
    , testCase "webfetch attaches an image to the conversation" $
        withStaticHttpServer (httpImageResponse pngBytes) $ \url ->
          withTemporaryDirectory "hutian-webfetch-image" $ \directory ->
            withJobRuntime directory directory $ \jobs -> do
              runtime <- testToolRuntime directory jobs Nothing silentOutput
              (status, conversation) <-
                runToolCallsWith
                  runtime
                  (toolCatalog (defaultToolConfig {toolWebfetch = ToolAllow}))
                  emptyConversation
                  [webfetchCallWith url]
              status @?= ToolsCompleted
              case conversation of
                [ToolResultEntry "call-1" text, UserImagesEntry "" [image]] -> do
                  assertBool
                    "the tool result names the image"
                    (("[image: " ++ url) `isInfixOf` text)
                  imageAttachmentMime image @?= "image/png"
                other -> assertFailure ("unexpected conversation: " ++ show other)
    , testCase "webfetch omits images for the completion endpoint" $
        withStaticHttpServer (httpImageResponse pngBytes) $ \url ->
          withTemporaryDirectory "hutian-webfetch-image-omitted" $ \directory ->
            withJobRuntime directory directory $ \jobs -> do
              base <- testToolRuntime directory jobs Nothing silentOutput
              let runtime = base {toolRuntimeImageSupport = False}
              (_, conversation) <-
                runToolCallsWith
                  runtime
                  (toolCatalog (defaultToolConfig {toolWebfetch = ToolAllow}))
                  emptyConversation
                  [webfetchCallWith url]
              case conversation of
                [ToolResultEntry "call-1" text] -> do
                  assertBool
                    "the result explains the omission"
                    ("[image omitted:" `isInfixOf` text)
                other -> assertFailure ("unexpected conversation: " ++ show other)
    , testCase "a large shell result is capped and saved" $
        withTemporaryDirectory "hutian-tool-capped" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            base <- testToolRuntime directory jobs Nothing silentOutput
            let runtime = base {toolRuntimeMaxToolResultBytes = 128}
            (_, conversation) <-
              runToolCallsWith
                runtime
                (toolCatalog (defaultToolConfig {toolShell = ToolAllow}))
                emptyConversation
                [shellCallWith "call-1" "printf '%0200d' 0"]
            case resultTexts conversation of
              [text] -> do
                assertBool
                  "the result carries a marker"
                  ("[output truncated:" `isInfixOf` text)
                case
                    [ line
                    | line <- lines text
                    , "complete output: " `isInfixOf` line
                    ] of
                  markerLine : _ ->
                    case reverse (words markerLine) of
                      word : _ -> do
                        let path = dropWhileEnd (== ']') word
                        contents <- readFile path
                        length contents @?= 200
                      [] -> assertFailure "the marker has no path word"
                  [] -> assertFailure "the marker does not name a file"
              other ->
                assertFailure
                  ("unexpected result count: " ++ show (length other))
    , testCase "a subagent answer is capped and saved" $
        withTemporaryDirectory "hutian-subagent-capped" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            base <- testToolRuntime directory jobs Nothing silentOutput
            let runtime =
                  base
                    { toolRuntimeMaxToolResultBytes = 128
                    , toolRuntimeSubagent =
                        \_ _ _ _ -> pure (Right (replicate 400 's'))
                    }
            (_, conversation) <-
              runToolCallsWith
                runtime
                (toolCatalog (defaultToolConfig {toolSubagent = [cheapAgent]}))
                emptyConversation
                [subagentCallWith "call-1" "task"]
            case resultTexts conversation of
              [text] -> do
                assertBool
                  "the subagent result carries a marker"
                  ("[output truncated:" `isInfixOf` text)
                assertBool
                  "the marker names the complete output"
                  ("complete output: " `isInfixOf` text)
              other ->
                assertFailure
                  ("unexpected result count: " ++ show (length other))
    , testCase "an interrupt cancels a running shell command" $
        withTemporaryDirectory "hutian-tool-interrupt" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            flag <- newInterruptFlag
            base <- testToolRuntime directory jobs Nothing silentOutput
            let runtime =
                  base
                    { toolRuntimeInterrupt = Just flag
                    , toolRuntimeShellTimeoutSeconds = 0
                    }
            _ <- forkIO (threadDelay 100000 >> setInterrupt flag)
            outcome <-
              timeout
                3000000
                ( runToolCallsWith
                    runtime
                    (toolCatalog (defaultToolConfig {toolShell = ToolAllow}))
                    emptyConversation
                    [shellCallWith "call-1" "sleep 5"]
                )
            case outcome of
              Nothing ->
                assertFailure "the interrupt did not stop the shell command"
              Just (status, conversation) -> do
                status @?= ToolsAborted
                resultTexts conversation @?= [abortedToolMessage]
    , testCase "quiet tool runs present nothing" $
        withTemporaryDirectory "hutian-tool-quiet" $ \directory ->
          withJobRuntime directory directory $ \jobs ->
            withPseudoTerminalOutput $ \readOutput -> do
              runtime <- testToolRuntime directory jobs Nothing silentOutput
              _ <-
                runToolCallsWith
                  runtime
                  (toolCatalog (defaultToolConfig {toolShell = ToolAllow}))
                  emptyConversation
                  [ToolCall "call-1" "shell" "{\"command\":\"printf out; printf err >&2\"}"]
              output <- readOutput
              output @?= ""
    , testCase "normal verbosity does not present a subagent as a generic tool call" $
        withTemporaryDirectory "hutian-verbosity" $ \directory ->
          withJobRuntime directory directory $ \jobs ->
            withPseudoTerminalOutput $ \readOutput -> do
              baseRuntime <- testToolRuntime directory jobs Nothing interactiveOutput
              let runtime =
                    baseRuntime
                      { toolRuntimeVerbosity = VerbosityNormal
                      , toolRuntimeSubagent = \_ _ _ _ -> pure (Right "final answer\n")
                      }
                  catalog =
                    toolCatalog
                      (defaultToolConfig {toolSubagent = [cheapAgent]})
              _ <-
                runToolCallsWith
                  runtime
                  catalog
                  emptyConversation
                  [subagentCall]
              output <- readOutput
              let plain = stripAnsi output
              assertBool
                "the subagent is not shown as a generic tool call"
                (not ("subagent" `isInfixOf` plain))
    , testCase "auto-approved tools record no decision event" $
        withTemporaryDirectory "hutian-transcript-tool" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            transcript <- openTranscript (directory </> "session")
            runtime <- testToolRuntime directory jobs (Just transcript) silentOutput
            _ <-
              runToolCallsWith
                runtime
                (toolCatalog (defaultToolConfig {toolShell = ToolAllow}))
                emptyConversation
                [ToolCall "call-1" "shell" "{\"command\":\"true\"}"]
            closeTranscript transcript
            jsonl <- readFile (directory </> "session.jsonl")
            assertBool "the request is recorded" $
              "\"type\":\"tool.request\"" `isInfixOf` jsonl
            assertBool "the result is recorded" $
              "\"type\":\"tool.result\"" `isInfixOf` jsonl
            assertBool "automatic approval is not a decision" $
              not ("\"type\":\"tool.decision\"" `isInfixOf` jsonl)
    , testCase "an aborted batch uses dotted MCP display names" $
        withTemporaryDirectory "hutian-transcript-mcp" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            transcript <- openTranscript (directory </> "session")
            let serverConfig =
                  McpServerConfig
                    { mcpServerName = "demo"
                    , mcpServerUrl = "http://127.0.0.1:1/mcp"
                    , mcpServerPolicy = ToolAllow
                    , mcpHandlers = HandlerConfigs Map.empty
                    }
                server =
                  McpServer
                    serverConfig
                    [McpTool "search" "Search" (object [])]
                catalog =
                  withMcpServers
                    [server]
                    ( toolCatalog
                        ( defaultToolConfig
                            { toolShell = ToolAsk
                            , toolMcp = [serverConfig]
                            }
                        )
                    )
                abortedOutput =
                  silentOutput
                    { outputConfirmToolCommand = \_ _ _ -> pure ToolAborted
                    , outputConfirmApproval = pure ToolAborted
                    }
            runtime <- testToolRuntime directory jobs (Just transcript) abortedOutput
            _ <-
              runToolCallsWith
                runtime
                catalog
                emptyConversation
                [ ToolCall "call-1" "shell" "{\"command\":\"true\"}"
                , ToolCall "call-2" "mcp__demo__search" "{\"query\":\"x\"}"
                ]
            closeTranscript transcript
            jsonl <- readFile (directory </> "session.jsonl")
            assertBool "the MCP request uses the dotted display name" $
              "\"displayName\":\"mcp.demo.search\"" `isInfixOf` jsonl
            assertBool "the MCP result uses the dotted display name" $
              "\"name\":\"mcp.demo.search\"" `isInfixOf` jsonl
            assertBool "the raw function name stays in the call payload" $
              "\"name\":\"mcp__demo__search\"" `isInfixOf` jsonl
    , testCase "result handler descriptions are appended to MCP tool definitions" $ do
        let handlerConfig =
              AgentConfig
                { agentModel = "cheap"
                , agentDescription = "Summarize the search results."
                , agentSystemPrompt = "Summarize."
                , agentTools = defaultToolConfig
                }
            serverConfig =
              demoServerConfig
                { mcpHandlers = HandlerConfigs (Map.fromList [("search", handlerConfig)])
                }
            catalog =
              withMcpServers [demoServer {mcpServerConfig = serverConfig}]
                (toolCatalog (defaultToolConfig {toolMcp = [serverConfig]}))
            definitions =
              LBS8.unpack (Aeson.encode (toolDefinitionsFor catalog))
        assertBool
          "handler description"
          ("Summarize the search results." `isInfixOf` definitions)
        assertBool
          "the description follows the tool description"
          ("Search the web.\\nSummarize the search results." `isInfixOf` definitions)
        assertBool
          "no handler wrapper text"
          (not ("Results from this tool" `isInfixOf` definitions))
    , testCase "same-turn calls run concurrently" $
        withTemporaryDirectory "hutian-batch-concurrent" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            started <- newMVar (0 :: Int)
            gate <- newEmptyMVar
            runtime <- testToolRuntime directory jobs Nothing silentOutput
            let concurrentRuntime =
                  runtime
                    { toolRuntimeSubagent = \_ _ _ prompt -> do
                        count <-
                          modifyMVar started $ \current ->
                            pure (current + 1, current + 1)
                        when (count == 2) (putMVar gate ())
                        readMVar gate
                        pure (Right ("answer " ++ prompt))
                    }
                catalog =
                  toolCatalog
                    (defaultToolConfig {toolSubagent = [cheapAgent]})
            outcome <-
              timeout
                2000000
                ( runToolCallsWith
                    concurrentRuntime
                    catalog
                    emptyConversation
                    [subagentCallWith "call-1" "one", subagentCallWith "call-2" "two"]
                )
            case outcome of
              Nothing -> assertFailure "same-turn subagents did not run concurrently"
              Just (status, conversation) -> do
                status @?= ToolsCompleted
                resultTexts conversation @?= ["answer one", "answer two"]
    , testCase "a batch limits how many calls run at once" $
        withTemporaryDirectory "hutian-batch-limited" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            active <- newIORef (0 :: Int)
            peak <- newIORef (0 :: Int)
            runtime <- testToolRuntime directory jobs Nothing silentOutput
            let limitedRuntime =
                  runtime
                    { toolRuntimeSubagent = \_ _ _ _ -> do
                        current <-
                          atomicModifyIORef' active $ \count ->
                            let next = count + 1 in (next, next)
                        atomicModifyIORef' peak (\seen -> (max seen current, ()))
                        threadDelay 50000
                        atomicModifyIORef' active (\count -> (count - 1, ()))
                        pure (Right "ok")
                    }
                catalog =
                  toolCatalog
                    (defaultToolConfig {toolSubagent = [cheapAgent]})
                calls =
                  [ subagentCallWith ("call-" ++ show number) (show number)
                  | number <- [1 .. 12 :: Int]
                  ]
            (status, conversation) <-
              runToolCallsWith
                limitedRuntime
                catalog
                emptyConversation
                calls
            status @?= ToolsCompleted
            length (resultTexts conversation) @?= 12
            readIORef peak >>= \maximumActive ->
              assertBool
                ("peak concurrency was " ++ show maximumActive)
                (maximumActive <= 8)
    , testCase "a subagent inside a batch asks for its tools" $
        withTemporaryDirectory "hutian-batch-subagent-ask" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            prompts <- newIORef ([] :: [String])
            decisions <- newIORef ([] :: [ToolApproval])
            let output =
                  silentOutput
                    { outputConfirmToolCommand = \_ name command -> do
                        atomicModifyIORef'
                          prompts
                          (\seen -> (seen ++ [name ++ " " ++ command], ()))
                        pure ToolApproved
                    }
                catalog =
                  toolCatalog
                    (defaultToolConfig {toolSubagent = [cheapAgent]})
            runtime <- testToolRuntime directory jobs Nothing output
            let askingRuntime =
                  runtime
                    { toolRuntimeSubagent = \subOutput _ _ prompt -> do
                        decision <-
                          outputConfirmToolCommand subOutput MainContext "shell" "echo"
                        atomicModifyIORef' decisions (\seen -> (decision : seen, ()))
                        pure (Right ("answer " ++ prompt))
                    }
            _ <-
              runToolCallsWith
                askingRuntime
                catalog
                emptyConversation
                [subagentCallWith "call-1" "one", subagentCallWith "call-2" "two"]
            readIORef prompts >>= (@?= ["shell echo", "shell echo"])
            readIORef decisions
              >>= (@?= [ToolApproved, ToolApproved])
    , testCase "same-turn results keep the request order" $
        withTemporaryDirectory "hutian-batch-order" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            runtime <- testToolRuntime directory jobs Nothing silentOutput
            (status, conversation) <-
              runToolCallsWith
                runtime
                (toolCatalog (defaultToolConfig {toolShell = ToolAllow}))
                emptyConversation
                [ shellCallWith "call-1" "sleep 0.05; printf first"
                , shellCallWith "call-2" "printf second"
                ]
            status @?= ToolsCompleted
            resultTexts conversation @?= ["first", "second"]
    , testCase "a batch is presented like a serial run" $
        withTemporaryDirectory "hutian-batch-presentation" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            events <- newIORef ([] :: [String])
            runtime <-
              testToolRuntime
                directory
                jobs
                Nothing
                (recordingOutput events (const ToolApproved))
            _ <-
              runToolCallsWith
                runtime
                (toolCatalog (defaultToolConfig {toolShell = ToolAllow}))
                emptyConversation
                [ shellCallWith "call-1" "sleep 0.05; printf first"
                , shellCallWith "call-2" "printf second"
                ]
            assertComesBefore
              events
              "command: shell sleep 0.05; printf first"
              "output: first"
            assertComesBefore events "output: first" "command: shell printf second"
            assertComesBefore events "command: shell printf second" "output: second"
    , testCase "the front call streams while it runs" $
        withTemporaryDirectory "hutian-batch-streaming" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            events <- newIORef ([] :: [String])
            shown <- newEmptyMVar
            let output =
                  silentOutput
                    { outputPresent = \event -> do
                        atomicModifyIORef'
                          events
                          (\seen -> (seen ++ [eventText event], ()))
                        case event of
                          PresentChunk "streamed" -> void (tryPutMVar shown ())
                          _ -> pure ()
                    }
                catalog =
                  toolCatalog
                    (defaultToolConfig {toolSubagent = [cheapAgent]})
            baseRuntime <- testToolRuntime directory jobs Nothing output
            let runtime =
                  baseRuntime
                    { toolRuntimeSubagent = \subOutput _ _ _ -> do
                        -- The presenter must show this while the call is still
                        -- running, otherwise the wait below never ends.
                        outputPresent subOutput (PresentChunk "streamed")
                        readMVar shown
                        pure (Right "done")
                    }
            outcome <-
              timeout
                2000000
                ( runToolCallsWith
                    runtime
                    catalog
                    emptyConversation
                    [subagentCallWith "call-1" "one", subagentCallWith "call-2" "two"]
                )
            case outcome of
              Nothing ->
                assertFailure "the front call's output was not streamed"
              Just (status, conversation) -> do
                status @?= ToolsCompleted
                resultTexts conversation @?= ["done", "done"]
    , testCase "a later call runs while an earlier approval is pending" $
        withTemporaryDirectory "hutian-batch-approval-concurrent" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            sibling <- newEmptyMVar
            let output =
                  silentOutput
                    { outputConfirmToolCommand = \_ _ _ -> do
                        readMVar sibling
                        pure ToolApproved
                    }
                catalog =
                  toolCatalog
                    ( defaultToolConfig
                        { toolShell = ToolAsk
                        , toolSubagent = [cheapAgent]
                        }
                    )
            baseRuntime <- testToolRuntime directory jobs Nothing output
            let runtime =
                  baseRuntime
                    { toolRuntimeSubagent = \_ _ _ prompt -> do
                        putMVar sibling ()
                        pure (Right ("answer " ++ prompt))
                    }
            outcome <-
              timeout
                2000000
                ( runToolCallsWith
                    runtime
                    catalog
                    emptyConversation
                    [ shellCallWith "call-1" "printf first"
                    , subagentCallWith "call-2" "two"
                    ]
                )
            case outcome of
              Nothing ->
                assertFailure
                  "the later call did not run while the approval was pending"
              Just (status, conversation) -> do
                status @?= ToolsCompleted
                resultTexts conversation @?= ["first", "answer two"]
    , testCase "approvals are asked as each call reaches the front" $
        withTemporaryDirectory "hutian-batch-approval" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            events <- newIORef ([] :: [String])
            runtime <-
              testToolRuntime
                directory
                jobs
                Nothing
                ( recordingOutput
                    events
                    ( \command ->
                        if "deny" `isInfixOf` command
                          then ToolDenied
                          else ToolApproved
                    )
                )
            (status, conversation) <-
              runToolCallsWith
                runtime
                (toolCatalog (defaultToolConfig {toolShell = ToolAsk}))
                emptyConversation
                [ shellCallWith "call-1" "touch first"
                , shellCallWith "call-2" "touch deny-me"
                ]
            status @?= ToolsCompleted
            doesFileExist (directory </> "first") >>= (@?= True)
            doesFileExist (directory </> "deny-me") >>= (@?= False)
            assertComesBefore
              events
              "prompt: shell touch first"
              "prompt: shell touch deny-me"
            assertComesBefore
              events
              "result: shell"
              "prompt: shell touch deny-me"
            let texts = resultTexts conversation
            length texts @?= 2
            assertBool
              "the denied slot reports the denial"
              (any ("did not approve the shell command" `isInfixOf`) texts)
    , testCase "an aborted approval stops the turn and later prompts" $
        withTemporaryDirectory "hutian-batch-abort" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            prompts <- newIORef ([] :: [String])
            let output =
                  silentOutput
                    { outputConfirmToolCommand = \_ _ command -> do
                        atomicModifyIORef' prompts (\seen -> (seen ++ [command], ()))
                        pure
                          ( if "second" `isInfixOf` command
                              then ToolAborted
                              else ToolApproved
                          )
                    }
                catalog =
                  toolCatalog
                    (defaultToolConfig {toolShell = ToolAsk})
            runtime <- testToolRuntime directory jobs Nothing output
            (status, conversation) <-
              runToolCallsWith
                runtime
                catalog
                emptyConversation
                [ shellCallWith "call-1" "touch first"
                , shellCallWith "call-2" "touch second"
                , shellCallWith "call-3" "touch third"
                ]
            status @?= ToolsAborted
            -- The first call was approved and ran before the abort; the third
            -- never prompts because the turn is already aborted.
            readIORef prompts
              >>= (@?= ["touch first", "touch second"])
            conversation
              @?= [ ToolResultEntry "call-1" ""
                  , ToolResultEntry "call-2" abortedToolMessage
                  , ToolResultEntry "call-3" abortedToolMessage
                  ]
            doesFileExist (directory </> "first") >>= (@?= True)
            doesFileExist (directory </> "second") >>= (@?= False)
            doesFileExist (directory </> "third") >>= (@?= False)
    , testCase "an abort suppresses the rest of the batch" $
        withTemporaryDirectory "hutian-batch-abort-output" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            events <- newIORef ([] :: [String])
            runtime <-
              testToolRuntime
                directory
                jobs
                Nothing
                ( recordingOutput
                    events
                    ( \command ->
                        if "second" `isInfixOf` command
                          then ToolAborted
                          else ToolApproved
                    )
                )
            (status, _) <-
              runToolCallsWith
                runtime
                (toolCatalog (defaultToolConfig {toolShell = ToolAsk}))
                emptyConversation
                [ shellCallWith "call-1" "touch first"
                , shellCallWith "call-2" "touch second"
                , ToolCall "call-3" "jobs" "{}"
                ]
            status @?= ToolsAborted
            readIORef events >>= \seen -> do
              assertBool
                "the approved call is shown"
                ("prompt: shell touch first" `elem` seen)
              assertBool
                "the aborted prompt is shown"
                ("prompt: shell touch second" `elem` seen)
              assertBool
                "nothing from the later call is shown"
                (not (any ("jobs" `isInfixOf`) seen))
    , testCase "each call is recorded in the transcript" $
        withTemporaryDirectory "hutian-batch-transcript" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            transcript <- openTranscript (directory </> "session")
            let catalog =
                  toolCatalog
                    (defaultToolConfig {toolShell = ToolAllow})
            runtime <- testToolRuntime directory jobs (Just transcript) silentOutput
            _ <-
              runToolCallsWith
                runtime
                catalog
                emptyConversation
                [ shellCallWith "call-1" "printf one"
                , shellCallWith "call-2" "printf two"
                ]
            closeTranscript transcript
            jsonl <- readFile (directory </> "session.jsonl")
            assertBool "first request" $
              "\"id\":\"call-1\"" `isInfixOf` jsonl
            assertBool "second request" $
              "\"id\":\"call-2\"" `isInfixOf` jsonl
            assertBool "first result" $
              "\"callId\":\"call-1\"" `isInfixOf` jsonl
            assertBool "second result" $
              "\"callId\":\"call-2\"" `isInfixOf` jsonl
    , testCase "batched transcript events keep request order" $
        withTemporaryDirectory "hutian-batch-transcript-order" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            transcript <- openTranscript (directory </> "session")
            let catalog =
                  toolCatalog
                    (defaultToolConfig {toolShell = ToolAllow})
            runtime <- testToolRuntime directory jobs (Just transcript) silentOutput
            _ <-
              runToolCallsWith
                runtime
                catalog
                emptyConversation
                [ shellCallWith "call-1" "sleep 0.1; printf one"
                , shellCallWith "call-2" "printf two"
                ]
            closeTranscript transcript
            jsonl <- readFile (directory </> "session.jsonl")
            let entries = lines jsonl
                findLine needles =
                  elemIndex
                    True
                    [ all (`isInfixOf` entry) needles
                    | entry <- entries
                    ]
                request1 = findLine ["\"type\":\"tool.request\"", "\"id\":\"call-1\""]
                result1 = findLine ["\"type\":\"tool.result\"", "\"callId\":\"call-1\""]
                request2 = findLine ["\"type\":\"tool.request\"", "\"id\":\"call-2\""]
                result2 = findLine ["\"type\":\"tool.result\"", "\"callId\":\"call-2\""]
                before first second =
                  case (first, second) of
                    (Just left, Just right) -> left < right
                    _ -> False
            assertBool "the first request precedes its result" (before request1 result1)
            assertBool "the first result precedes the second request" (before result1 request2)
            assertBool "the second request precedes its result" (before request2 result2)
    , testCase "nested transcript events use the batch queue" $
        withTemporaryDirectory "hutian-batch-transcript-nested" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            transcript <- openTranscript (directory </> "session")
            base <- testToolRuntime directory jobs (Just transcript) silentOutput
            let runtime =
                  base
                    { toolRuntimeSubagent =
                        \_ record _ _ -> do
                          record (TranscriptAssistant MainContext "nested" [])
                          pure (Right "subagent answer")
                    }
                catalog =
                  toolCatalog
                    (defaultToolConfig {toolSubagent = [cheapAgent]})
            _ <-
              runToolCallsWith
                runtime
                catalog
                emptyConversation
                [ subagentCallWith "call-1" "task"
                , shellCallWith "call-2" "printf two"
                ]
            closeTranscript transcript
            jsonl <- readFile (directory </> "session.jsonl")
            let entries = lines jsonl
                findLine needles =
                  elemIndex
                    True
                    [ all (`isInfixOf` entry) needles
                    | entry <- entries
                    ]
                nested = findLine ["\"text\":\"nested\""]
                secondRequest =
                  findLine ["\"type\":\"tool.request\"", "\"displayName\":\"shell\""]
                before first second =
                  case (first, second) of
                    (Just left, Just right) -> left < right
                    _ -> False
            assertBool "the nested event precedes the second call" (before nested secondRequest)
    , testCase "one failing call does not discard the others" $
        withTemporaryDirectory "hutian-batch-exception" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            runtime <- testToolRuntime directory jobs Nothing silentOutput
            let exceptionRuntime =
                  runtime
                    { toolRuntimeSubagent = \_ _ _ prompt ->
                        if prompt == "boom"
                          then ioError (userError "boom")
                          else pure (Right "fine")
                    }
                catalog =
                  toolCatalog
                    (defaultToolConfig {toolSubagent = [cheapAgent]})
            (status, conversation) <-
              runToolCallsWith
                exceptionRuntime
                catalog
                emptyConversation
                [subagentCallWith "call-1" "boom", subagentCallWith "call-2" "fine"]
            status @?= ToolsCompleted
            let texts = resultTexts conversation
            length texts @?= 2
            assertBool "the thrown call is reported" (any ("boom" `isInfixOf`) texts)
            assertBool "the other call still returns" ("fine" `isInfixOf` concat texts)
    , testCase "an asynchronous worker cancellation aborts the batch without hanging" $
        withTemporaryDirectory "hutian-batch-async" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            runtime <- testToolRuntime directory jobs Nothing silentOutput
            let asyncRuntime =
                  runtime
                    { toolRuntimeSubagent = \_ _ _ _ -> throwIO ThreadKilled
                    }
                catalog =
                  toolCatalog
                    (defaultToolConfig {toolShell = ToolAllow, toolSubagent = [cheapAgent]})
            (status, conversation) <-
              runToolCallsWith
                asyncRuntime
                catalog
                emptyConversation
                [ subagentCallWith "call-1" "boom"
                , shellCallWith "call-2" "printf ok"
                ]
            status @?= ToolsAborted
            let texts = resultTexts conversation
            assertBool
              "the cancelled call reports an abort"
              (any (abortedToolMessage `isInfixOf`) texts)
    , testCase "a refused call does not stop the others" $
        withTemporaryDirectory "hutian-batch-refuse" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            runtime <- testToolRuntime directory jobs Nothing silentOutput
            (status, conversation) <-
              runToolCallsWith
                runtime
                (toolCatalog (defaultToolConfig {toolShell = ToolAllow}))
                emptyConversation
                [ ToolCall "call-1" "missing" "{}"
                , shellCallWith "call-2" "printf ok"
                ]
            status @?= ToolsCompleted
            resultTexts conversation
              @?= [ "tool error: unknown tool: missing"
                  , "ok"
                  ]
    , testCase "diagnostics are presented in call order" $
        withTemporaryDirectory "hutian-batch-diagnostic" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            events <- newIORef ([] :: [String])
            baseRuntime <-
              testToolRuntime
                directory
                jobs
                Nothing
                (recordingOutput events (const ToolApproved))
            let runtime =
                  baseRuntime
                    { toolRuntimeSubagent = \_ _ _ _ -> pure (Left "boom")
                    }
                catalog =
                  toolCatalog
                    ( defaultToolConfig
                        { toolShell = ToolAllow
                        , toolSubagent = [cheapAgent]
                        }
                    )
            (status, conversation) <-
              runToolCallsWith
                runtime
                catalog
                emptyConversation
                [subagentCallWith "call-1" "fail", shellCallWith "call-2" "printf ok"]
            status @?= ToolsCompleted
            assertComesBefore events "error: boom" "command: shell printf ok"
            resultTexts conversation @?= ["boom", "ok"]
    ]

shellCallWith :: String -> String -> ToolCall
shellCallWith callId command =
  ToolCall callId "shell" (jsonText (object ["command" .= command]))

subagentCallWith :: String -> String -> ToolCall
subagentCallWith callId prompt =
  ToolCall callId "cheap" (jsonText (object ["prompt" .= prompt]))

resultTexts :: Conversation -> [String]
resultTexts conversation =
  [text | ToolResultEntry _ text <- conversation]

-- | An output that records every presentation in order, so a test can assert
-- that a batch reads like a serial run. Approvals are recorded on the same list
-- and answered by the given function.
recordingOutput :: IORef [String] -> (String -> ToolApproval) -> Output
recordingOutput events confirm =
  silentOutput
    { outputPresent = record . eventText
    , outputDiagnostic = record . ("error: " ++)
    , outputConfirmToolCommand = \_ name command -> do
        record ("prompt: " ++ name ++ " " ++ command)
        pure (confirm command)
    , outputConfirmApproval = do
        record "prompt: approval"
        pure (confirm "approval")
    }
  where
    record text = atomicModifyIORef' events (\seen -> (seen ++ [text], ()))

eventText :: OutputEvent -> String
eventText event =
  case event of
    PresentChunk text -> "chunk: " ++ text
    PresentToolCommand _ name command -> "command: " ++ name ++ " " ++ command
    PresentToolArguments _ name arguments -> "arguments: " ++ name ++ " " ++ arguments
    PresentToolLabel _ name -> "label: " ++ name
    PresentCapturedOutput captured -> "output: " ++ capturedOutputText captured
    PresentResultLabel _ name _ -> "result: " ++ name
    PresentTextBlock text -> "text: " ++ text
    PresentGrayLine message -> "gray: " ++ message
    PresentSubagentPrompt label prompt -> "subagent: " ++ label ++ " " ++ prompt
    _ -> "event"

-- | Assert that the first text was recorded before the second.
assertComesBefore :: IORef [String] -> String -> String -> Assertion
assertComesBefore events earlier later = do
  seen <- readIORef events
  case (elemIndex earlier seen, elemIndex later seen) of
    (Just first, Just second) ->
      assertBool
        ("expected \"" ++ earlier ++ "\" before \"" ++ later ++ "\" in " ++ show seen)
        (first < second)
    (Nothing, _) ->
      assertFailure ("missing event " ++ show earlier ++ " in " ++ show seen)
    (_, Nothing) ->
      assertFailure ("missing event " ++ show later ++ " in " ++ show seen)

shellCall :: ToolCall
shellCall = shellCallWith "call-1" "ls -la"

planShell :: ToolPolicy -> ToolCall -> ToolPlan
planShell policy = planToolWith (shellCatalog policy)

shellCatalog :: ToolPolicy -> ToolCatalog
shellCatalog policy = toolCatalog (defaultToolConfig {toolShell = policy})

webfetchCall :: ToolCall
webfetchCall = ToolCall "call-1" "webfetch" "{\"url\":\"https://example.test/page\"}"

webfetchCallWith :: String -> ToolCall
webfetchCallWith url =
  ToolCall "call-1" "webfetch" (jsonText (object ["url" .= url]))

pngBytes :: BS.ByteString
pngBytes = BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]

httpImageResponse :: BS.ByteString -> BS.ByteString
httpImageResponse body =
  BS8.pack
    ( "HTTP/1.1 200 OK\r\n"
        ++ "Content-Type: image/png\r\n"
        ++ "Content-Length: "
        ++ show (BS.length body)
        ++ "\r\nConnection: close\r\n\r\n"
    )
    <> body

subagentCall :: ToolCall
subagentCall = subagentCallWith "call-1" "summarize this"

cheapAgent :: SubagentConfig
cheapAgent =
  SubagentConfig
    { subagentName = "cheap"
    , subagentAgent =
        AgentConfig
          { agentModel = "cheap-upstream"
          , agentDescription = "Summarize pages when current information is needed."
          , agentSystemPrompt = "Summarize pages."
          , agentTools = defaultToolConfig
          }
    }

demoServerConfig :: McpServerConfig
demoServerConfig =
  McpServerConfig
    { mcpServerName = "demo"
    , mcpServerUrl = "https://mcp.example.test/mcp"
    , mcpServerPolicy = ToolAllow
    , mcpHandlers = HandlerConfigs Map.empty
    }

demoServer :: McpServer
demoServer =
  McpServer
    { mcpServerConfig = demoServerConfig
    , mcpServerTools = [demoSearch]
    }

demoSearch :: McpTool
demoSearch =
  McpTool
    { mcpToolName = "search"
    , mcpToolDescription = "Search the web."
    , mcpToolInputSchema =
        object
          [ "type" .= ("object" :: String)
          , "properties"
              .= object ["query" .= object ["type" .= ("string" :: String)]]
          ]
    }

mcpToolsConfig :: ToolCatalog
mcpToolsConfig =
  withMcpServers [demoServer] (toolCatalog (defaultToolConfig {toolMcp = [demoServerConfig]}))

mcpToolsWith :: ToolPolicy -> ToolCatalog
mcpToolsWith policy =
  withMcpServers
    [demoServer {mcpServerConfig = demoServerConfig {mcpServerPolicy = policy}}]
    (toolCatalog (defaultToolConfig {toolMcp = [demoServerConfig {mcpServerPolicy = policy}]}))

mcpCall :: ToolCall
mcpCall =
  ToolCall
    "call-1"
    "mcp__demo__search"
    "{\"query\":\"haskell\"}"

configuredTools :: ToolCatalog
configuredTools =
  toolCatalog
    ( defaultToolConfig
        { toolShell = ToolAllow
        , toolWebfetch = ToolAllow
        , toolSubagent = [cheapAgent]
        }
    )

backgroundCall :: ToolCall
backgroundCall = ToolCall "call-1" "shell_background" "{\"command\":\"sleep 10\"}"

jobsCall :: ToolCall
jobsCall = ToolCall "call-1" "jobs" "{}"

jobOutputCall :: Int -> String -> ToolCall
jobOutputCall index = ToolCall ("call-" ++ show index) "job_output"

jobKillCall :: Int -> String -> ToolCall
jobKillCall index = ToolCall ("call-" ++ show index) "job_kill"

-- The definition shape is tested through the LLM request body; this small
-- helper keeps the name order check readable.
toolNameOf :: Value -> String
toolNameOf (Object tool) =
  case KeyMap.lookup "function" tool of
    Just (Object functionObject) ->
      case KeyMap.lookup "name" functionObject of
        Just (String name) -> Text.unpack name
        _ -> ""
    _ -> ""
toolNameOf _ = ""
