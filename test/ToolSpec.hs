{-# LANGUAGE OverloadedStrings #-}

module ToolSpec (tests) where

import Control.Concurrent.MVar (modifyMVar, newEmptyMVar, newMVar, putMVar, readMVar)
import Control.Monad (unless, when)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Foldable (toList)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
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
  , lineCount
  , maxJobOutputLines
  )
import Hutian.Jobs.Runtime (JobRuntime, withJobRuntime)
import Hutian.Json (jsonText, objectField)
import Hutian.Mcp (newMcpSessionCache)
import Hutian.Output (Output (..), interactiveOutput, silentOutput)
import Hutian.Context (TurnContext (..))
import Hutian.Render (ToolApproval (..))
import Hutian.Policy (ToolPolicy (..))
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
import Hutian.Tool.Exec (ToolRuntime (..), runToolCalls, runToolCallsWith)
import Hutian.Transcript.Recorder (Transcript, closeTranscript, openTranscript)
import Hutian.Verbosity (Verbosity (..))
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit
import TestSupport (stripAnsi, testJobId, withPseudoTerminalOutput, withTemporaryDirectory)

tests :: TestTree
tests =
  testGroup
    "tool"
    [ testCase "allowed policies run a valid shell command" $
        planTool ToolAllow shellCall @?= PlanExecute RunNow (RunShell Foreground "ls -la")
    , testCase "ask policies request approval for a valid command" $
        planTool ToolAsk shellCall @?= PlanExecute AskUser (RunShell Foreground "ls -la")
    , testCase "allowed policies start a background command" $
        planTool ToolAllow backgroundCall
          @?= PlanExecute RunNow (RunShell Background "sleep 10")
    , testCase "ask policies request approval for a background command" $
        planTool ToolAsk backgroundCall
          @?= PlanExecute AskUser (RunShell Background "sleep 10")
    , testCase "deny policies refuse every shell tool without reaching the shell" $ do
        planTool ToolDeny shellCall
          @?= PlanRefuse "tool error: the model shell tools are disabled"
        planTool ToolDeny backgroundCall
          @?= PlanRefuse "tool error: the model shell tools are disabled"
        planTool ToolDeny jobsCall
          @?= PlanRefuse "tool error: the model shell tools are disabled"
        planTool ToolDeny (ToolCall "call-1" "other" "not-json")
          @?= PlanRefuse "tool error: the model shell tools are disabled"
    , testCase "job reads run without approval and kill asks in ask mode" $ do
        planTool ToolAsk jobsCall @?= PlanExecute RunNow ListJobs
        planTool ToolAsk (jobOutputCall 2 "{\"job_id\":2}")
          @?= PlanExecute RunNow (ReadJobOutput (testJobId 2) defaultJobOutputLines)
        planTool ToolAsk (jobKillCall 3 "{\"job_id\":3}")
          @?= PlanExecute AskUser (KillJob (testJobId 3))
    , testCase "job output accepts an explicit line count" $
        planTool
          ToolAllow
          (jobOutputCall 2 "{\"job_id\":2,\"lines\":20}")
          @?= PlanExecute RunNow (ReadJobOutput (testJobId 2) (lineCount 20))
    , testCase "job ids must be positive integers" $ do
        planTool ToolAllow (jobOutputCall 0 "{\"job_id\":0}")
          @?= PlanRefuse "tool error: job_id must be a positive integer"
        planTool ToolAllow (jobKillCall 1 "{\"job_id\":-1}")
          @?= PlanRefuse "tool error: job_id must be a positive integer"
        planTool ToolAllow (jobKillCall 1 "{\"job_id\":\"1\"}")
          @?= PlanRefuse "tool error: job_id must be a positive integer"
    , testCase "a missing job id is refused" $
        planTool ToolAllow (jobKillCall 1 "{}")
          @?= PlanRefuse "tool error: missing integer argument: job_id"
    , testCase "job output line counts are clamped" $ do
        planTool
          ToolAllow
          (jobOutputCall 1 "{\"job_id\":1,\"lines\":0}")
          @?= PlanExecute RunNow (ReadJobOutput (testJobId 1) (lineCount 0))
        planTool
          ToolAllow
          (jobOutputCall 1 ("{\"job_id\":1,\"lines\":" ++ show (maxJobOutputLines + 1) ++ "}"))
          @?= PlanExecute RunNow (ReadJobOutput (testJobId 1) (lineCount maxJobOutputLines))
    , testCase "a non-integer line count is refused" $
        planTool
          ToolAllow
          (jobOutputCall 1 "{\"job_id\":1,\"lines\":\"10\"}")
          @?= PlanRefuse "tool error: lines must be an integer"
    , testCase "unknown tools are refused" $
        planTool
          ToolAllow
          (ToolCall "call-1" "other" "{\"command\":\"ls\"}")
          @?= PlanRefuse "tool error: unknown tool: other"
    , testCase "malformed arguments are refused" $
        planTool ToolAllow (ToolCall "call-1" "shell" "not-json")
          @?= PlanRefuse "tool error: tool arguments are not a JSON object"
    , testCase "a missing command argument is refused" $
        planTool ToolAllow (ToolCall "call-1" "shell" "{}")
          @?= PlanRefuse "tool error: missing string argument: command"
    , testCase "empty and whitespace-only commands are refused" $ do
        planTool ToolAllow (ToolCall "call-1" "shell" "{\"command\":\"\"}")
          @?= PlanRefuse "tool error: the shell command is empty"
        planTool ToolAllow (ToolCall "call-1" "shell" "{\"command\":\"  \\n\\t\"}")
          @?= PlanRefuse "tool error: the shell command is empty"
    , testCase "empty background commands are refused" $
        planTool ToolAllow (ToolCall "call-1" "shell_background" "{\"command\":\" \"}")
          @?= PlanRefuse "tool error: the shell command is empty"
    , testCase "command text is preserved exactly" $
        planTool
          ToolAllow
          (ToolCall "call-1" "shell" "{\"command\":\"  printf 'hi'  \"}")
          @?= PlanExecute RunNow (RunShell Foreground "  printf 'hi'  ")
    , testCase "tool definitions describe every advertised tool" $
        map toolNameOf toolDefinitions
          @?= ["shell", "shell_background", "jobs", "job_output", "job_kill", "parallel"]
    , testCase "the job output description states the applied line limits" $
        assertBool
          "expected the plain numeric limits"
          ("defaults to 50 and is capped at 500" `isInfixOf` show toolDefinitions)
    , testCase "configured tools are advertised together" $
        map toolNameOf (toolDefinitionsFor configuredTools)
          @?= [ "shell"
              , "shell_background"
              , "jobs"
              , "job_output"
              , "job_kill"
              , "webfetch"
              , "cheap"
              , "parallel"
              ]
    , testCase "parallel is advertised when only webfetch is enabled" $
        map
          toolNameOf
          (toolDefinitionsFor (toolCatalog (defaultToolConfig {toolWebfetch = ToolAllow})))
          @?= ["webfetch", "parallel"]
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
          @?= ["mcp__demo__search", "parallel"]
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
    , testCase "tool output terminates stdout and stderr separately" $
        withTemporaryDirectory "hutian-tool-output" $ \directory ->
          withJobRuntime directory directory $ \jobs ->
            withPseudoTerminalOutput $ \readOutput -> do
              _ <-
                runToolCalls
                  jobs
                  directory
                  ToolAllow
                  emptyConversation
                  [ToolCall "call-1" "shell" "{\"command\":\"printf out; printf err >&2\"}"]
              output <- readOutput
              let plain = stripAnsi output
              assertBool "stdout must end its own line" ("out\r\n" `isInfixOf` plain)
              assertBool "stderr must end its own line" ("err\r\n" `isInfixOf` plain)
    , testCase "quiet tool runs present nothing" $
        withTemporaryDirectory "hutian-tool-quiet" $ \directory ->
          withJobRuntime directory directory $ \jobs ->
            withPseudoTerminalOutput $ \readOutput -> do
              runtime <- testRuntime directory jobs Nothing silentOutput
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
              baseRuntime <- testRuntime directory jobs Nothing interactiveOutput
              let runtime =
                    baseRuntime
                      { toolRuntimeVerbosity = VerbosityNormal
                      , toolRuntimeSubagent = \_ _ _ -> pure (Right "final answer\n")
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
            runtime <- testRuntime directory jobs (Just transcript) silentOutput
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
                    Nothing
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
            runtime <- testRuntime directory jobs (Just transcript) abortedOutput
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
    , testCase "parallel plans mixed tool calls in order" $
        planToolWith parallelToolsConfig parallelCall
          @?= PlanExecute
            RunNow
            ( Parallel
                [ ToolCall "call-1.1" "shell" (jsonText shellArguments)
                , ToolCall "call-1.2" "cheap" (jsonText subagentArguments)
                , ToolCall "call-1.3" "mcp__demo__search" (jsonText mcpSearchArguments)
                ]
            )
    , testCase "parallel rejects empty, malformed, and unknown calls" $ do
        planToolWith parallelToolsConfig (parallelWith "{\"calls\":[]}")
          @?= PlanRefuse "tool error: parallel needs at least one call"
        planToolWith parallelToolsConfig (parallelWith "{\"calls\":{}}")
          @?= PlanRefuse "tool error: calls must be an array"
        planToolWith parallelToolsConfig (parallelWith "{}")
          @?= PlanRefuse "tool error: missing array argument: calls"
        planToolWith parallelToolsConfig (parallelWith "{\"calls\":[{\"tool\":\"missing\",\"arguments\":{}}]}")
          @?= PlanRefuse "tool error: parallel cannot run tool: missing"
        planToolWith
          parallelToolsConfig
          (parallelWith "{\"calls\":[{\"tool\":\"parallel\",\"arguments\":{\"calls\":[]}}]}")
          @?= PlanRefuse "tool error: parallel cannot run tool: parallel"
        planToolWith parallelToolsConfig (parallelWith "{\"calls\":[42]}")
          @?= PlanRefuse "tool error: each parallel call must be a JSON object"
    , testCase "parallel batches any other tool" $
        planToolWith parallelToolsConfig (parallelWith "{\"calls\":[{\"tool\":\"jobs\",\"arguments\":{}}]}")
          @?= PlanExecute RunNow (Parallel [ToolCall "call-1.1" "jobs" (jsonText (object []))])
    , testCase "parallel enumerates the advertised tool names" $ do
        parallelToolNames (toolDefinitionsFor parallelToolsConfig)
          @?= [ "shell"
              , "shell_background"
              , "jobs"
              , "job_output"
              , "job_kill"
              , "cheap"
              , "mcp__demo__search"
              ]
        parallelToolNames (toolDefinitionsFor configuredTools)
          @?= [ "shell"
              , "shell_background"
              , "jobs"
              , "job_output"
              , "job_kill"
              , "webfetch"
              , "cheap"
              ]
    , testCase "parallel accepts batches larger than eight calls" $
        case
            planToolWith
              parallelToolsConfig
              (parallelWith (jsonText (object ["calls" .= nineCalls]))) of
          PlanExecute RunNow (Parallel calls) -> length calls @?= 9
          other -> assertFailure ("unexpected plan: " ++ show other)
    , testCase "parallel returns outputs in request order" $
        withTemporaryDirectory "hutian-parallel" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            runtime <- testRuntime directory jobs Nothing silentOutput
            (_, conversation) <-
              runParallelTest
                runtime
                (toolCatalog (defaultToolConfig {toolShell = ToolAllow}))
                [ shellBatchCall "sleep 0.05; printf first"
                , shellBatchCall "printf second"
                ]
            output <- singleResult conversation
            assertBool
              "results keep the request order"
              ("Result 1 (shell):\nfirst\n\nResult 2 (shell):\nsecond\n" `isInfixOf` output)
    , testCase "parallel shows each call's arguments before running" $
        withTemporaryDirectory "hutian-parallel-preview" $ \directory ->
          withJobRuntime directory directory $ \jobs ->
            withPseudoTerminalOutput $ \readOutput -> do
              runtime <- testRuntime directory jobs Nothing interactiveOutput
              _ <-
                runToolCallsWith
                  runtime
                  (toolCatalog (defaultToolConfig {toolShell = ToolAllow}))
                  emptyConversation
                  [ parallelCallWith
                      [ shellBatchCall "printf first"
                      , shellBatchCall "printf second"
                      ]
                  ]
              output <- readOutput
              let plain = stripAnsi output
              assertBool
                "the calls are nested under parallel"
                ("parallel.shell" `isInfixOf` plain)
              assertBool
                "the first command is shown"
                ("printf first" `isInfixOf` plain)
              assertBool
                "the second command is shown"
                ("printf second" `isInfixOf` plain)
    , testCase "parallel subagents run in parallel and deny approval prompts" $
        withTemporaryDirectory "hutian-parallel-subagents" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            started <- newMVar (0 :: Int)
            gate <- newEmptyMVar
            decisions <- newIORef ([] :: [ToolApproval])
            runtime <- testRuntime directory jobs Nothing silentOutput
            let concurrentRuntime =
                  runtime
                    { toolRuntimeSubagent = \output _ prompt -> do
                        decision <- outputConfirmToolCommand output MainContext "shell" "echo"
                        atomicModifyIORef' decisions (\seen -> (decision : seen, ()))
                        count <- modifyMVar started $ \current -> pure (current + 1, current + 1)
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
                ( runParallelTest
                    concurrentRuntime
                    catalog
                    [subagentBatchCall "one", subagentBatchCall "two"]
                )
            case outcome of
              Nothing -> assertFailure "parallel subagents did not run in parallel"
              Just (status, conversation) -> do
                status @?= ToolsCompleted
                output <- singleResult conversation
                assertBool "first answer is present" ("answer one" `isInfixOf` output)
                assertBool "second answer is present" ("answer two" `isInfixOf` output)
            readIORef decisions >>= \seen ->
              assertBool
                "nested subagents deny ask tools"
                (not (null seen) && all (== ToolDenied) seen)
    , testCase "parallel collects approvals before running and keeps denials in place" $
        withTemporaryDirectory "hutian-parallel-approval" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            prompts <- newIORef ([] :: [String])
            let output =
                  silentOutput
                    { outputConfirmToolCommand = \_ _ command -> do
                        previous <- readIORef prompts
                        unless (null previous) $ do
                          firstExists <- doesFileExist (directory </> "first")
                          assertBool
                            "the first call ran before the second approval"
                            (not firstExists)
                        writeIORef prompts (previous ++ [command])
                        pure
                          ( if "deny" `isInfixOf` command
                              then ToolDenied
                              else ToolApproved
                          )
                    }
                catalog =
                  toolCatalog
                    (defaultToolConfig {toolShell = ToolAsk})
            runtime <- testRuntime directory jobs Nothing output
            (status, conversation) <-
              runParallelTest
                runtime
                catalog
                [shellBatchCall "touch first", shellBatchCall "touch deny-me"]
            status @?= ToolsCompleted
            doesFileExist (directory </> "first") >>= (@?= True)
            doesFileExist (directory </> "deny-me") >>= (@?= False)
            readIORef prompts >>= (@?= ["touch first", "touch deny-me"])
            outputText <- singleResult conversation
            assertBool
              "the denied slot reports the denial"
              ( "tool error: the user did not approve the shell command"
                  `isInfixOf` outputText
              )
    , testCase "an aborted parallel approval aborts the whole batch" $
        withTemporaryDirectory "hutian-parallel-abort" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            let output =
                  silentOutput
                    { outputConfirmToolCommand = \_ _ _ -> pure ToolAborted
                    }
                catalog =
                  toolCatalog
                    (defaultToolConfig {toolShell = ToolAsk})
            runtime <- testRuntime directory jobs Nothing output
            (status, conversation) <-
              runParallelTest
                runtime
                catalog
                [shellBatchCall "touch first", shellBatchCall "touch second"]
            status @?= ToolsAborted
            conversation @?= [ToolResultEntry "call-1" abortedToolMessage]
            doesFileExist (directory </> "first") >>= (@?= False)
            doesFileExist (directory </> "second") >>= (@?= False)
    , testCase "parallel records each inner call in the transcript" $
        withTemporaryDirectory "hutian-parallel-transcript" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            transcript <- openTranscript (directory </> "session")
            let catalog =
                  toolCatalog
                    (defaultToolConfig {toolShell = ToolAllow})
            runtime <- testRuntime directory jobs (Just transcript) silentOutput
            _ <-
              runParallelTest
                runtime
                catalog
                [shellBatchCall "printf one", shellBatchCall "printf two"]
            closeTranscript transcript
            jsonl <- readFile (directory </> "session.jsonl")
            assertBool "first inner request" $
              "\"id\":\"call-1.1\"" `isInfixOf` jsonl
            assertBool "second inner request" $
              "\"id\":\"call-1.2\"" `isInfixOf` jsonl
            assertBool "first inner result" $
              "\"callId\":\"call-1.1\"" `isInfixOf` jsonl
            assertBool "second inner result" $
              "\"callId\":\"call-1.2\"" `isInfixOf` jsonl
    , testCase "parallel keeps the other results when one inner call throws" $
        withTemporaryDirectory "hutian-parallel-exception" $ \directory ->
          withJobRuntime directory directory $ \jobs -> do
            runtime <- testRuntime directory jobs Nothing silentOutput
            let exceptionRuntime =
                  runtime
                    { toolRuntimeSubagent = \_ _ prompt ->
                        if prompt == "boom"
                          then ioError (userError "boom")
                          else pure (Right "fine")
                    }
                catalog =
                  toolCatalog
                    (defaultToolConfig {toolSubagent = [cheapAgent]})
            (status, conversation) <-
              runParallelTest
                exceptionRuntime
                catalog
                [subagentBatchCall "boom", subagentBatchCall "fine"]
            status @?= ToolsCompleted
            output <- singleResult conversation
            assertBool "the thrown call is reported" ("boom" `isInfixOf` output)
            assertBool "the other call still returns" ("fine" `isInfixOf` output)
    ]

parallelWith :: String -> ToolCall
parallelWith = ToolCall "call-1" "parallel"

parallelCallWith :: [Value] -> ToolCall
parallelCallWith calls =
  parallelWith (jsonText (object ["calls" .= calls]))

runParallelTest :: ToolRuntime -> ToolCatalog -> [Value] -> IO (ToolRun, Conversation)
runParallelTest runtime catalog calls =
  runToolCallsWith runtime catalog emptyConversation [parallelCallWith calls]

singleResult :: Conversation -> IO String
singleResult conversation =
  case reverse conversation of
    ToolResultEntry _ output : _ -> pure output
    _ -> assertFailure "expected a tool result" >> pure ""

testRuntime :: FilePath -> JobRuntime -> Maybe Transcript -> Output -> IO ToolRuntime
testRuntime directory jobs transcript output = do
  mcpSessions <- newMcpSessionCache
  pure
    ToolRuntime
      { toolRuntimeJobs = jobs
      , toolRuntimeWorkingDirectory = directory
      , toolRuntimeContext = MainContext
      , toolRuntimeVerbosity = VerbosityHigh
      , toolRuntimeOutput = output
      , toolRuntimeMcpSessions = mcpSessions
      , toolRuntimeTranscript = transcript
      , toolRuntimeSubagent = \_ _ _ -> pure (Left "not configured")
      , toolRuntimeHandler = \_ _ _ _ _ -> pure (Left "not configured")
      }

shellBatchCall :: String -> Value
shellBatchCall command =
  object
    [ "tool" .= ("shell" :: String)
    , "arguments" .= object ["command" .= command]
    ]

subagentBatchCall :: String -> Value
subagentBatchCall prompt =
  object
    [ "tool" .= ("cheap" :: String)
    , "arguments" .= object ["prompt" .= prompt]
    ]

mcpBatchCall :: String -> Value
mcpBatchCall query =
  object
    [ "tool" .= ("mcp__demo__search" :: String)
    , "arguments" .= object ["query" .= query]
    ]

shellArguments :: Value
shellArguments = object ["command" .= ("printf hi" :: String)]

subagentArguments :: Value
subagentArguments = object ["prompt" .= ("go" :: String)]

mcpSearchArguments :: Value
mcpSearchArguments = object ["query" .= ("haskell" :: String)]

parallelCall :: ToolCall
parallelCall =
  parallelCallWith
    [ shellBatchCall "printf hi"
    , subagentBatchCall "go"
    , mcpBatchCall "haskell"
    ]

nineCalls :: [Value]
nineCalls = replicate 9 (shellBatchCall "true")

parallelToolsConfig :: ToolCatalog
parallelToolsConfig =
  withMcpServers
    [demoServer]
    ( toolCatalog
        ( defaultToolConfig
            { toolShell = ToolAllow
            , toolSubagent = [cheapAgent]
            , toolMcp = [demoServerConfig]
            }
        )
    )

shellCall :: ToolCall
shellCall = ToolCall "call-1" "shell" "{\"command\":\"ls -la\"}"

webfetchCall :: ToolCall
webfetchCall = ToolCall "call-1" "webfetch" "{\"url\":\"https://example.test/page\"}"

subagentCall :: ToolCall
subagentCall = ToolCall "call-1" "cheap" "{\"prompt\":\"summarize this\"}"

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
    , mcpServerSession = Nothing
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

-- | The tool names in the parallel schema's enum.
parallelToolNames :: [Value] -> [String]
parallelToolNames definitions =
  case filter ((== "parallel") . toolNameOf) definitions of
    definition : _ ->
      case
          objectField "function" definition
            >>= objectField "parameters"
            >>= objectField "properties"
            >>= objectField "calls"
            >>= objectField "items"
            >>= objectField "properties"
            >>= objectField "tool"
            >>= objectField "enum" of
        Just (Array values) -> [Text.unpack name | String name <- toList values]
        _ -> []
    [] -> []
