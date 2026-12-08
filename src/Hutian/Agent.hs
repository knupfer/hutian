-- | Model turns, tool execution, subagents, and terminal input. The composition
-- root in "Main" creates one 'RuntimeEnv' and passes it to every entry point,
-- instead of threading the working directory, job runtime, settings, and
-- interrupt flag through each function.
module Hutian.Agent
  ( RuntimeEnv (..)
  , discoverMcpSettings
  , runInput
  , runBatchInput
  ) where

import Control.Monad (unless, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import Data.Char (isSpace)
import Data.Maybe (fromMaybe)
import Hutian.Command (TerminalInput (..), classifyTerminalInput)
import Hutian.Console
  ( consoleIsInteractive
  , consoleWidth
  , consoleWriteErrorLine
  , printOutputLabelIn
  , withGrayOutput
  , withRespondingCursor
  , withoutEcho
  )
import Hutian.Context
  ( TurnContext (MainContext)
  , askLabel
  , subagentContext
  )
import Hutian.Conversation
  ( Conversation
  , appendResultWithImages
  , appendTerminal
  , emptyConversation
  )
import Hutian.Editor (InputMode (..))
import Hutian.Highlight (sanitizeOutputBytes)
import Hutian.Http.Client (HttpClient)
import Hutian.Image (ImageAttachment)
import Hutian.Interrupt (InterruptFlag)
import Hutian.Jobs.Runtime (JobRuntime)
import Hutian.Llm
  ( Api (..)
  , LlmOutput (..)
  , LlmResult (..)
  , LlmSettings (..)
  , ModelName (..)
  , SystemPrompt (..)
  , apiFor
  , runLlmContinuation
  , runLlmWithToolsWithImages
  , systemPromptFor
  )
import Hutian.Llm.Loop (LlmLoop (..), runToolLoopWithResult)
import Hutian.Mcp (McpSessionCache, discoverMcpServers)
import Hutian.Mcp.Protocol (mcpHandlerName)
import Hutian.Output (Output (..), OutputEvent (..))
import Hutian.Render (OutputKind (..))
import Hutian.Shell
  ( runShellCommand
  , runShellCommandStreaming
  )
import Hutian.Tool (toolDefinitionsText)
import Hutian.Tool.Catalog
  ( ToolCatalog
  , catalogMcp
  , mcpServerConfig
  , toolCatalog
  , withMcpServers
  )
import Hutian.Tool.Catalog.Cache (ToolCatalogCache, cachedToolCatalog)
import Hutian.Tool.Config
  ( AgentConfig (..)
  , SubagentConfig (..)
  , ToolConfig (..)
  )
import Hutian.Tool.Error (toolError)
import Hutian.Tool.Exec (ToolRuntime (..), runToolCallsWith)
import Hutian.Transcript (TranscriptEvent (..))
import Hutian.Verbosity
  ( Verbosity (..)
  , handlerBodyVisible
  )
import System.IO (stderr, stdout)

-- | Everything a model turn needs. Constructing it once in "Main" keeps the
-- signatures below small and makes the shared state explicit.
data RuntimeEnv = RuntimeEnv
  { envWorkingDirectory :: FilePath
  , envJobs :: JobRuntime
  , envSettings :: LlmSettings
  , envInterrupt :: InterruptFlag
  , envHttp :: HttpClient
  , envMcpSessions :: McpSessionCache
  -- | Discovered subagent and handler catalogs, so each of their MCP servers is
  -- initialized once per session instead of on every call.
  , envToolCatalogs :: ToolCatalogCache
  -- | The byte budget for one model-visible tool result.
  , envMaxToolResultBytes :: Int
  -- | The limit for one foreground shell command, in seconds.
  , envShellTimeoutSeconds :: Int
  -- | Structured session recording, if the user requested a transcript. The
  -- callback is replaced by a queue sink for a batched call.
  , envRecord :: TranscriptEvent -> IO ()
  -- | How turns present their activity. Batch runs use the silent output.
  , envOutput :: Output
  }

-- | How an agent's prompt is announced. Result handlers use tool-output
-- styling and show their body only at high verbosity because it is the raw
-- tool result.
data PromptPresentation
  = SubagentPromptPresentation
  | HandlerPromptPresentation Bool

-- | Discover every MCP server in a catalog and replace its configured entries
-- with the discovery results. The reporter carries diagnostics through the
-- caller's output, so they stay in call order during a concurrent turn.
discoverCatalog :: McpSessionCache -> (String -> IO ()) -> ToolCatalog -> IO ToolCatalog
discoverCatalog sessions report catalog = do
  servers <-
    discoverMcpServers
      sessions
      report
      (map mcpServerConfig (catalogMcp catalog))
  pure (withMcpServers servers catalog)

-- | Discover the MCP tools configured by a tool configuration.
discoverTools :: McpSessionCache -> Output -> ToolConfig -> IO ToolCatalog
discoverTools sessions output =
  discoverCatalog sessions (outputDiagnostic output) . toolCatalog

-- | Replace the settings' catalog with one whose MCP servers are discovered.
discoverMcpSettings :: McpSessionCache -> LlmSettings -> IO LlmSettings
discoverMcpSettings sessions settings = do
  -- Startup discovery happens before any turn, so it reports directly.
  tools <- discoverCatalog sessions consoleWriteErrorLine (settingTools settings)
  pure settings {settingTools = tools}

runInput :: RuntimeEnv -> InputMode -> String -> Conversation -> IO Conversation
runInput env mode text conversation =
  case mode of
    LlmInput -> do
      unless (all isSpace text) $
        recordEvent env (TranscriptInput LlmInput text)
      runLlmInput env conversation text
    TermInput ->
      runTerminalInput
        (envWorkingDirectory env)
        (envRecord env)
        conversation
        text

recordEvent :: RuntimeEnv -> TranscriptEvent -> IO ()
recordEvent = envRecord

-- | Run a prompt through the model, executing any tools it requests and
-- feeding the results back until it produces a final answer.
runLlmInput :: RuntimeEnv -> Conversation -> String -> IO Conversation
runLlmInput env conversation prompt =
  withoutEcho $ withRespondingCursor $ do
    let runtime = toolRuntime env MainContext
    fst
      <$> runModelTurn
        (envInterrupt env)
        (envSettings env)
        runtime
        conversation
        prompt
        []

-- | Run one non-interactive turn and return only the main agent's final answer.
-- The runtime suppresses reasoning, tool calls, and tool output, while errors
-- still reach stderr.
runBatchInput :: RuntimeEnv -> String -> [ImageAttachment] -> IO (Either String String)
runBatchInput env prompt images = do
  unless (all isSpace prompt) $
    recordEvent env (TranscriptInput LlmInput prompt)
  mapM_ (recordEvent env . TranscriptImage MainContext) images
  let runtime = toolRuntime env MainContext
  (conversation, result) <-
    runModelTurn
      (envInterrupt env)
      (envSettings env)
      runtime
      emptyConversation
      prompt
      images
  recordEvent env (TranscriptConversationSnapshot conversation)
  pure (finalAnswer "hutian: the model returned no answer" result)

-- | The answer text of a finished turn, or the caller's message when the model
-- produced none.
finalAnswer :: String -> LlmResult -> Either String String
finalAnswer missing result =
  case llmResponseText result of
    Just answer -> Right answer
    Nothing -> Left missing

-- | Send one prompt, then run the tool/continuation loop until the model
-- answers. Returns the updated conversation and the result that ended the turn.
-- The runtime context selects the output palette, so the initial request and
-- every continuation always agree.
runModelTurn
  :: InterruptFlag
  -> LlmSettings
  -> ToolRuntime
  -> Conversation
  -> String
  -> [ImageAttachment]
  -> IO (Conversation, LlmResult)
runModelTurn interrupt settings runtime conversation prompt images = do
  output <- llmOutputFor runtime
  let recordTranscript = toolRuntimeRecord runtime
      context = toolRuntimeContext runtime
      recordAssistant result =
        case (llmResponseText result, llmToolCalls result) of
          (Nothing, []) -> pure ()
          (answer, calls) ->
            recordTranscript
              (TranscriptAssistant context (fromMaybe "" answer) calls)
      loop =
        LlmLoop
          { loopRunTools = runToolCallsWith runtime (settingTools settings)
          , loopContinue = \current -> do
              next <- runLlmContinuation output interrupt settings current
              recordAssistant next
              pure next
          }
  result <-
    runLlmWithToolsWithImages output interrupt settings conversation prompt images
  recordAssistant result
  runToolLoopWithResult
    loop
    interrupt
    ( appendResultWithImages
        (Just prompt)
        images
        (llmResponseText result)
        (llmToolCalls result)
        conversation
    )
    result

-- | The runtime for one model turn. Subagents reuse the same API, settings,
-- job runtime, and interrupt flag, but substitute their own model, system
-- prompt, and tools. They run synchronously inside the tool call, so only the
-- final answer is appended to the caller's conversation.
toolRuntime :: RuntimeEnv -> TurnContext -> ToolRuntime
toolRuntime env context =
  ToolRuntime
    { toolRuntimeJobs = envJobs env
    , toolRuntimeWorkingDirectory = envWorkingDirectory env
    , toolRuntimeContext = context
    , toolRuntimeVerbosity = settingVerbosity (envSettings env)
    , toolRuntimeMaxToolResultBytes = envMaxToolResultBytes env
    , toolRuntimeShellTimeoutSeconds = envShellTimeoutSeconds env
    , toolRuntimeInterrupt = Just (envInterrupt env)
    , toolRuntimeOutput = envOutput env
    , toolRuntimeMcpSessions = envMcpSessions env
    , toolRuntimeHttp = envHttp env
    , toolRuntimeImageSupport =
        case apiFor (settingUrl (envSettings env)) of
          ChatApi -> True
          CompletionApi -> False
    , toolRuntimeRecord = envRecord env
    , toolRuntimeSubagent = runSubagent env context
    , toolRuntimeHandler = runResultHandler env context
    }

runSubagent
  :: RuntimeEnv
  -> TurnContext
  -> Output
  -> (TranscriptEvent -> IO ())
  -> SubagentConfig
  -> String
  -> IO (Either String String)
runSubagent env context output record config =
  runAgent
    env
    output
    record
    context
    SubagentPromptPresentation
    (subagentName config)
    (subagentAgent config)

-- | Run a tool-result handler. The handler receives only the tool result as its
-- prompt, and only its final answer is returned. Its own tool results use its
-- own handlers, never the caller's.
runResultHandler
  :: RuntimeEnv
  -> TurnContext
  -> Output
  -> (TranscriptEvent -> IO ())
  -> String
  -> String
  -> AgentConfig
  -> String
  -> IO (Either String String)
runResultHandler env parent output record serverName localName =
  runAgent
    env
    output
    record
    parent
    (HandlerPromptPresentation displayedOutput)
    (mcpHandlerName serverName localName)
  where
    displayedOutput =
      handlerBodyVisible (settingVerbosity (envSettings env))

runAgent
  :: RuntimeEnv
  -> Output
  -> (TranscriptEvent -> IO ())
  -> TurnContext
  -> PromptPresentation
  -> String
  -> AgentConfig
  -> String
  -> IO (Either String String)
runAgent env output record parent presentation agentName agent prompt = do
  -- The name is only unique within one tool namespace. Nested configurations
  -- may reuse it, so the cached catalog is keyed by the agent's tools as well;
  -- otherwise the second agent would inherit the first agent's policies and
  -- discovered MCP servers. Encoding the whole identity avoids relying on a
  -- derived 'Show' text.
  let agentKind =
        case presentation of
          SubagentPromptPresentation -> "subagent"
          HandlerPromptPresentation _ -> "handler"
      toolKey =
        BL.toStrict
          (Aeson.encode (agentKind, agentName, agentTools agent))
  tools <-
    cachedToolCatalog
      (envToolCatalogs env)
      toolKey
      (discoverTools (envMcpSessions env) output (agentTools agent))
  let childContext = subagentContext parent agentName
      subagentSettings =
        (envSettings env)
          { settingModel = ModelName (agentModel agent)
          , settingSystemPrompt = SystemPrompt (agentSystemPrompt agent)
          , settingTools = tools
          }
      childEnv =
        env
          { envSettings = subagentSettings
          , envOutput = output
          , envRecord = record
          }
      runtime = toolRuntime childEnv childContext
  when (settingVerbosity (envSettings env) == VerbosityHigh) $ do
    outputPresent
      output
      (PresentSystemPrompt childContext (systemPromptFor subagentSettings))
    outputPresent
      output
      ( PresentToolDefinitions
          childContext
          (toolDefinitionsText (settingTools subagentSettings))
      )
  case presentation of
    SubagentPromptPresentation ->
      outputPresent output (PresentSubagentPrompt (askLabel childContext) prompt)
    HandlerPromptPresentation showBody ->
      -- The handler runs as a subagent, so its label uses the child palette.
      outputPresent
        output
        (PresentHandlerPrompt childContext (askLabel childContext) showBody prompt)
  record
    (TranscriptAgentPrompt childContext (askLabel childContext) prompt)
  (_, finalResult) <-
    runModelTurn
      (envInterrupt childEnv)
      subagentSettings
      runtime
      emptyConversation
      prompt
      []
  pure (finalAnswer (toolError "the subagent returned no answer") finalResult)

-- | The output sink for one runtime, so the initial request and every
-- continuation use the same palette and verbosity. The presentation event is
-- routed through the runtime's output, which drops it in batch mode.
llmOutputFor :: ToolRuntime -> IO LlmOutput
llmOutputFor runtime = do
  width <- consoleWidth
  pure
    LlmOutput
      { llmOutputWrite =
          outputPresent (toolRuntimeOutput runtime) . PresentChunk
      , llmOutputErrorLine = \message -> do
          toolRuntimeRecord runtime (TranscriptDiagnostic message)
          outputDiagnostic (toolRuntimeOutput runtime) message
      , llmOutputContext = toolRuntimeContext runtime
      , llmOutputVerbosity = toolRuntimeVerbosity runtime
      , llmOutputWidth = width
      , llmOutputRecord = toolRuntimeRecord runtime
      , llmOutputHttp = toolRuntimeHttp runtime
      }

runTerminalInput :: FilePath -> (TranscriptEvent -> IO ()) -> Conversation -> String -> IO Conversation
runTerminalInput workingDirectory record conversation text =
  case classifyTerminalInput text of
    NoTerminalInput -> pure conversation
    SingleLineInput line -> runTerminalScript workingDirectory record conversation line
    MultiLineInput script -> runTerminalScript workingDirectory record conversation script

runTerminalScript :: FilePath -> (TranscriptEvent -> IO ()) -> Conversation -> String -> IO Conversation
runTerminalScript workingDirectory record conversation command = do
  record (TranscriptTerminalCommand command)
  printOutputLabelIn MainContext "shell" TermOutput
  withGrayOutput (runStreamingCommand record workingDirectory command)
  pure (appendTerminal command conversation)

-- | Run a command the user typed. A terminal gets inherited stdio so
-- full-screen programs work; otherwise output is streamed through the
-- sanitizer so escape sequences do not reach logs.
runStreamingCommand :: (TranscriptEvent -> IO ()) -> FilePath -> String -> IO ()
runStreamingCommand record workingDirectory command = do
  interactive <- consoleIsInteractive
  result <-
    if interactive
      then runShellCommand workingDirectory command
      else
        runShellCommandStreaming
          sanitizeOutputBytes
          stdout
          stderr
          workingDirectory
          command
  case result of
    Left message -> do
      record (TranscriptDiagnostic message)
      consoleWriteErrorLine message
    Right () -> pure ()
