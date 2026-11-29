{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Terminal-side execution of model tool calls. Planning is pure and lives in
-- "Hutian.Tool"; this module only carries out the resulting plan.
module Hutian.Tool.Exec
  ( ToolRuntime (..)
  , ToolRun (..)
  , runToolCalls
  , runToolCallsWith
  ) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, displayException, throwIO, try)
import Control.Monad (foldM, forM, forM_, when)
import Data.Aeson (Value)
import Hutian.Console (consoleWriteErrorLine)
import Hutian.Conversation
  ( Conversation
  , ConversationEntry (..)
  , ToolCall (..)
  , abortedToolMessage
  , appendToolResult
  )
import Hutian.Context (TurnContext (MainContext), askLabel, subagentContext)
import Hutian.Json (jsonText)
import Hutian.Jobs
  ( jobKillResult
  , jobListResult
  , jobOutputResult
  , jobStartedLine
  )
import Hutian.Jobs.Runtime
  ( JobRuntime
  , killJob
  , listJobs
  , readJobOutput
  , startJob
  )
import Hutian.Mcp (McpSessionCache, callMcpToolWithSessions, newMcpSessionCache)
import Hutian.Mcp.Protocol (mcpErrorText, mcpToolDisplayName)
import Hutian.Output
  ( Output (..)
  , OutputEvent (..)
  , interactiveOutput
  , silentOutput
  )
import Hutian.Policy (ToolPolicy)
import Hutian.Render
  ( OutputKind (..)
  , ToolApproval (..)
  , trailingNewline
  )
import Hutian.Shell
  ( capturedOutputText
  , runShellCommandCaptured
  )
import Hutian.Tool
  ( Approval (..)
  , CommandMode (..)
  , ToolAction (..)
  , ToolPlan (..)
  , ToolRun (..)
  , planTool
  , planToolWith
  )
import Hutian.Tool.Catalog
  ( McpTool (..)
  , ToolCatalog
  , mcpServerHandlersOf
  , mcpServerNameOf
  )
import Hutian.Tool.Config
  ( HandlerConfig
  , SubagentConfig (..)
  , handlerConfigFor
  )
import Hutian.Transcript
  ( ToolOutcome (..)
  , ToolResult (..)
  , TranscriptEvent (..)
  )
import Hutian.Transcript.Recorder
  ( Transcript
  , recordTranscriptMaybe
  )
import Hutian.Web (fetchResultText, fetchUrl)
import Hutian.Verbosity
  ( RenderMode (..)
  , Verbosity (..)
  , outputBodyVisible
  , renderMode
  )

-- | The effects a tool run can reach. 'toolRuntimeContext' selects the main or
-- subagent palette. The callbacks keep the executor independent of the model
-- loop that runs a subagent or a tool-result handler.
data ToolRuntime = ToolRuntime
  { toolRuntimeJobs :: JobRuntime
  , toolRuntimeWorkingDirectory :: FilePath
  , toolRuntimeContext :: TurnContext
  , toolRuntimeVerbosity :: Verbosity
  -- | How calls, results, and approval questions are presented.
  , toolRuntimeOutput :: Output
  , toolRuntimeMcpSessions :: McpSessionCache
  -- | Structured recording, independent of what the terminal displays.
  , toolRuntimeTranscript :: Maybe Transcript
  -- | The output sink is explicit so a batched call can run a nested agent
  -- without presenting its live output.
  , toolRuntimeSubagent :: Output -> SubagentConfig -> String -> IO (Either String String)
  , toolRuntimeHandler :: Output -> String -> String -> HandlerConfig -> String -> IO (Either String String)
  }

-- | Run the requested calls with a shell-only policy. This preserves the shell
-- tool entry point used by tests and direct callers.
runToolCalls :: JobRuntime -> FilePath -> ToolPolicy -> Conversation -> [ToolCall] -> IO (ToolRun, Conversation)
runToolCalls jobs workingDirectory policy conversation calls = do
  mcpSessions <- newMcpSessionCache
  runToolCallsPlanned
    (planTool policy)
    ToolRuntime
      { toolRuntimeJobs = jobs
      , toolRuntimeWorkingDirectory = workingDirectory
      , toolRuntimeContext = MainContext
      , toolRuntimeVerbosity = VerbosityHigh
      , toolRuntimeOutput = interactiveOutput
      , toolRuntimeMcpSessions = mcpSessions
      , toolRuntimeTranscript = Nothing
      , toolRuntimeSubagent = \_ _ _ ->
          pure (Left "tool error: the model subagent tools are disabled")
      , toolRuntimeHandler = \_ _ _ _ _ ->
          pure (Left "tool error: the model result handler is disabled")
      }
    conversation
    calls

-- | Run the requested calls using the full tool configuration. A turn's calls
-- run concurrently, but their results keep the request order.
runToolCallsWith :: ToolRuntime -> ToolCatalog -> Conversation -> [ToolCall] -> IO (ToolRun, Conversation)
runToolCallsWith runtime catalog =
  runToolCallsPlanned (planToolWith catalog) runtime

recordTool :: ToolRuntime -> TranscriptEvent -> IO ()
recordTool runtime = recordTranscriptMaybe (toolRuntimeTranscript runtime)

-- | The human-facing tool name. MCP calls use the dotted display name in the
-- transcript, matching the handler and subagent context paths.
planDisplayName :: ToolPlan -> ToolCall -> String
planDisplayName plan call =
  case plan of
    PlanExecute _ (CallMcp server tool _) ->
      mcpToolDisplayName (mcpServerNameOf server) (mcpToolName tool)
    _ -> toolCallName call

-- | Dispatch a turn's calls. One call keeps the live, streaming path; a batch
-- collects every approval first and presents its results once all calls have
-- finished.
runToolCallsPlanned
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> Conversation
  -> [ToolCall]
  -> IO (ToolRun, Conversation)
runToolCallsPlanned _ _ conversation [] = pure (ToolsCompleted, conversation)
runToolCallsPlanned planner runtime conversation [call] =
  runToolCall planner runtime conversation call
runToolCallsPlanned planner runtime conversation calls =
  runToolCallBatch planner runtime conversation calls

-- | One call in a batch and the approval collected for it before the batch
-- started.
data BatchItem = BatchItem
  { batchItemCall :: ToolCall
  , batchItemPlan :: ToolPlan
  , batchItemDecision :: Maybe ToolApproval
  }

-- | One finished call. The name and text are both shown to the reader and fed
-- back to the model, so they are computed once.
data BatchResult = BatchResult
  { batchResultName :: String
  , batchResultText :: String
  }

-- | Run every call in one turn concurrently. Approvals are collected first, so
-- prompts cannot race. Results are appended and presented in request order
-- even though the calls finish in any order.
runToolCallBatch
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> Conversation
  -> [ToolCall]
  -> IO (ToolRun, Conversation)
runToolCallBatch planner runtime conversation calls = do
  let output = toolRuntimeOutput runtime
      context = toolRuntimeContext runtime
  items <- collectBatchApprovals planner output context calls
  if any ((== Just ToolAborted) . batchItemDecision) items
    then abortBatch runtime conversation items
    else do
      mapM_ (previewBatchCall output context) items
      results <- mapConcurrentlyOrdered (map (runBatchCall runtime) items)
      presentBatchResults runtime results
      let conversation' =
            foldl
              ( \current (item, result) ->
                  appendToolResult
                    (toolCallId (batchItemCall item))
                    (batchResultText result)
                    current
              )
              conversation
              (zip items results)
      pure (ToolsCompleted, conversation')

-- | Plan every call and ask for each approval in request order. An abort stops
-- the questions; the remaining calls are reported as aborted without running.
collectBatchApprovals
  :: (ToolCall -> ToolPlan)
  -> Output
  -> TurnContext
  -> [ToolCall]
  -> IO [BatchItem]
collectBatchApprovals planner output context calls = go [] (map planned calls)
  where
    planned call = (call, planner call)
    go acc [] = pure (reverse acc)
    go acc ((call, plan) : rest) = do
      decision <-
        case plan of
          PlanExecute AskUser action ->
            Just <$> confirmActionFor output context call action
          _ -> pure Nothing
      let item = BatchItem call plan decision
      case decision of
        Just ToolAborted ->
          pure (reverse (item : acc) ++ pending rest)
        _ -> go (item : acc) rest
    pending = map (\(call, plan) -> BatchItem call plan Nothing)

-- | Record and append an aborted result for every call without running any.
abortBatch :: ToolRuntime -> Conversation -> [BatchItem] -> IO (ToolRun, Conversation)
abortBatch runtime conversation items = do
  conversation' <- foldM (abortOne (toolRuntimeContext runtime)) conversation items
  pure (ToolsAborted, conversation')
  where
    abortOne context current item = do
      let call = batchItemCall item
          displayName = planDisplayName (batchItemPlan item) call
      recordTool runtime (TranscriptToolRequest context displayName call)
      case batchItemDecision item of
        Just decision ->
          recordTool runtime (TranscriptToolDecision context (toolCallId call) decision)
        Nothing -> pure ()
      recordTool runtime
        ( TranscriptToolResult
            context
            (ToolResult (toolCallId call) displayName ToolFailed abortedToolMessage)
        )
      pure (appendToolResult (toolCallId call) abortedToolMessage current)

-- | Show the start of an action that runs without an approval prompt. Approval
-- prompts present their own command or arguments, so this only covers the
-- immediate path.
presentActionStart :: Output -> TurnContext -> ToolCall -> ToolAction -> IO ()
presentActionStart output context call action =
  case action of
    RunShell _ command ->
      outputPresent output (PresentToolCommand context (toolCallName call) command)
    FetchUrl url ->
      outputPresent output (PresentToolCommand context "webfetch" url)
    CallMcp server tool arguments ->
      presentMcpArguments
        output
        context
        (mcpToolDisplayName (mcpServerNameOf server) (mcpToolName tool))
        arguments
    ListJobs ->
      outputPresent output (PresentToolLabel context "jobs")
    ReadJobOutput {} ->
      outputPresent output (PresentToolLabel context "job_output")
    KillJob {} ->
      outputPresent output (PresentToolLabel context "job_kill")
    RunSubagent {} -> pure ()

-- | Show an automatic call before the batch starts. Calls that needed approval
-- were already shown by the prompt. A subagent prompt is shown here because the
-- batched subagent runs with a silent output sink.
previewBatchCall :: Output -> TurnContext -> BatchItem -> IO ()
previewBatchCall output context item =
  case (batchItemDecision item, batchItemPlan item) of
    (Nothing, PlanExecute _ action) -> do
      presentActionStart output context (batchItemCall item) action
      case action of
        RunSubagent agent prompt ->
          outputPresent
            output
            ( PresentSubagentPrompt
                (askLabel (subagentContext context (subagentName agent)))
                prompt
            )
        _ -> pure ()
    _ -> pure ()

-- | Run one call with its collected approval and suppress its live output. The
-- outer batch presents the ordered results after every call has finished.
runBatchCall
  :: ToolRuntime
  -> BatchItem
  -> IO BatchResult
runBatchCall runtime item = do
  let call = batchItemCall item
      plan = batchItemPlan item
      innerRuntime =
        runtime
          { toolRuntimeOutput = batchOutput (batchItemDecision item)
          }
  outcome <-
    try
      ( do
          (_, conversation) <-
            runToolCallWithPlan innerRuntime [] call plan
          pure (callResultText call conversation)
      )
      :: IO (Either SomeException String)
  pure
    BatchResult
      { batchResultName = planDisplayName plan call
      , batchResultText =
          either
            (\exception -> "tool error: " ++ displayException exception)
            id
            outcome
      }
  where
    batchOutput (Just decision) =
      silentOutput
        { outputConfirmToolCommand = \_ _ _ -> pure decision
        , outputConfirmApproval = pure decision
        }
    batchOutput Nothing = silentOutput

-- | Print one labelled result per call in request order.
presentBatchResults :: ToolRuntime -> [BatchResult] -> IO ()
presentBatchResults runtime results = do
  let output = toolRuntimeOutput runtime
      context = toolRuntimeContext runtime
      showOutputBody =
        outputBodyVisible
          (modeToolOutput (renderMode (toolRuntimeVerbosity runtime) context))
  forM_ results $ \result -> do
    outputPresent
      output
      (PresentResultLabel context (batchResultName result) ToolOutput)
    when showOutputBody (outputPresent output (PresentTextBlock (batchResultText result)))

callResultText :: ToolCall -> Conversation -> String
callResultText call conversation =
  case [text | ToolResultEntry callId text <- conversation, callId == toolCallId call] of
    text : _ -> text
    [] -> "tool error: the tool call produced no result"

runToolCall
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> Conversation
  -> ToolCall
  -> IO (ToolRun, Conversation)
runToolCall planner runtime conversation call =
  runToolCallWithPlan runtime conversation call (planner call)

runToolCallWithPlan
  :: ToolRuntime
  -> Conversation
  -> ToolCall
  -> ToolPlan
  -> IO (ToolRun, Conversation)
runToolCallWithPlan runtime conversation call plan = do
  recordTool runtime (TranscriptToolRequest context transcriptName call)
  case plan of
    PlanRefuse message -> refuse message
    PlanExecute approval action -> do
      decision <-
        case approval of
          RunNow -> describeAction action >> pure ToolApproved
          AskUser -> confirmAction action
      -- Only an interactive approval has a decision worth recording. RunNow is
      -- the policy's automatic path, not a user response.
      case approval of
        AskUser ->
          recordTool runtime (TranscriptToolDecision context (toolCallId call) decision)
        RunNow -> pure ()
      case decision of
        ToolApproved -> executeAction action
        ToolDenied -> refuse (deniedMessage action)
        ToolAborted -> aborted
  where
    transcriptName = planDisplayName plan call
    jobs = toolRuntimeJobs runtime
    workingDirectory = toolRuntimeWorkingDirectory runtime
    context = toolRuntimeContext runtime
    output = toolRuntimeOutput runtime
    toolOutput =
      modeToolOutput (renderMode (toolRuntimeVerbosity runtime) context)
    showOutputBody = outputBodyVisible toolOutput
    present = outputPresent output

    refuse message = do
      recordToolResult ToolFailed message
      pure (ToolsCompleted, appendToolResult (toolCallId call) message conversation)

    aborted = do
      recordToolResult ToolFailed abortedToolMessage
      pure (ToolsAborted, appendToolResult (toolCallId call) abortedToolMessage conversation)

    finish :: Either String String -> IO (ToolRun, Conversation)
    finish = either finishError finishRaw

    finishError message = do
      consoleWriteErrorLine message
      recordToolResult ToolFailed message
      pure (ToolsCompleted, appendToolResult (toolCallId call) message conversation)

    finishRaw raw = do
      recordToolResult ToolSucceeded raw
      pure (ToolsCompleted, appendToolResult (toolCallId call) raw conversation)

    recordToolResult outcome message =
      recordTool runtime
        ( TranscriptToolResult
            context
            (ToolResult (toolCallId call) transcriptName outcome message)
        )

    finishResult handlerConfig serverName toolName raw =
      case handlerConfig of
        Nothing -> finishRaw raw
        Just config -> do
          result <-
            outputSubagentCursor output
              (toolRuntimeHandler runtime output serverName toolName config raw)
          case result of
            Left message -> finishError message
            Right answer ->
              pure (ToolsCompleted, appendToolResult (toolCallId call) answer conversation)

    -- Show a call before it runs. Approval-capable actions show their own label
    -- inside 'confirmAction', so this only handles the immediate path.
    describeAction = presentActionStart output context call

    confirmAction = confirmActionFor output context call

    deniedMessage action =
      case action of
        RunShell {} -> "tool error: the user did not approve the shell command"
        FetchUrl {} -> "tool error: the user did not approve the webfetch"
        CallMcp {} -> "tool error: the user did not approve the MCP tool call"
        KillJob {} -> "tool error: the user did not approve stopping the job"
        _ -> "tool error: the user did not approve the tool call"

    executeAction action =
      case action of
        RunShell mode command -> runPlanned mode command
        ListJobs -> runJobsTool
        ReadJobOutput target requestedLines -> runJobOutputTool target requestedLines
        KillJob target -> runJobKillTool target
        FetchUrl url -> runWebfetchTool url
        RunSubagent agent prompt -> runSubagentTool agent prompt
        CallMcp server tool arguments -> runMcpTool server tool arguments

    runPlanned mode command =
      case mode of
        Foreground -> do
          present (PresentResultLabel context (toolCallName call) ToolOutput)
          finish
            =<< executeShellTool
              output
              (outputBodyVisible toolOutput)
              workingDirectory
              command
        Background -> do
          present (PresentResultLabel context (toolCallName call) ToolOutput)
          result <- startJob jobs command
          case result of
            Left message -> finishError message
            Right job -> do
              let message = jobStartedLine job
              when showOutputBody (present (PresentGrayLine message))
              finishRaw message

    runJobsTool = do
      present (PresentToolLabel context "jobs")
      present (PresentResultLabel context "jobs" ToolOutput)
      current <- listJobs jobs
      when showOutputBody (present (PresentJobList current))
      finishRaw (jobListResult current)

    runJobOutputTool target requestedLines = do
      present (PresentToolLabel context "job_output")
      present (PresentResultLabel context "job_output" ToolOutput)
      result <- readJobOutput jobs target requestedLines
      case result of
        Left message -> finishError message
        Right (job, output', truncation) -> do
          when showOutputBody (present (PresentJobLog output' truncation))
          finishRaw (jobOutputResult job output' truncation)

    runJobKillTool target = do
      present (PresentToolLabel context "job_kill")
      present (PresentResultLabel context "job_kill" ToolOutput)
      result <- killJob jobs target
      case result of
        Left message -> finishError message
        Right (job, activity) -> do
          let message = jobKillResult activity job
          when showOutputBody (present (PresentGrayLine message))
          finishRaw message

    runWebfetchTool url = do
      present (PresentResultLabel context "webfetch" ToolOutput)
      result <- fetchUrl url
      case result of
        Left message -> finishError message
        Right fetched -> do
          let text = fetchResultText fetched
          when showOutputBody (present (PresentTextBlock text))
          finishRaw text

    runSubagentTool agent prompt = do
      result <- outputSubagentCursor output (toolRuntimeSubagent runtime output agent prompt)
      finish result

    runMcpTool server tool arguments = do
      let localName = mcpToolName tool
          serverName = mcpServerNameOf server
          displayName = mcpToolDisplayName serverName localName
          handlerConfig =
            handlerConfigFor localName (mcpServerHandlersOf server)
      result <-
        callMcpToolWithSessions
          (toolRuntimeMcpSessions runtime)
          server
          tool
          arguments
      case result of
        Left failure -> finishError (mcpErrorText failure)
        Right text -> do
          let formatted = trailingNewline text
          case handlerConfig of
            Nothing -> do
              present (PresentResultLabel context displayName ToolOutput)
              when showOutputBody (present (PresentTextBlock formatted))
            Just _ -> pure ()
          finishResult handlerConfig serverName localName formatted

-- | Show an MCP call's arguments before it runs or before it is approved.
presentMcpArguments :: Output -> TurnContext -> String -> Value -> IO ()
presentMcpArguments output context displayName arguments =
  outputPresent
    output
    (PresentToolArguments context displayName (jsonText arguments))

-- | Ask for one action's approval. A batched call is approved exactly like a
-- direct one.
confirmActionFor :: Output -> TurnContext -> ToolCall -> ToolAction -> IO ToolApproval
confirmActionFor output context call action =
  case action of
    RunShell _ command ->
      outputConfirmToolCommand output context (toolCallName call) command
    FetchUrl url ->
      outputConfirmToolCommand output context "webfetch" url
    CallMcp server tool arguments -> do
      presentMcpArguments
        output
        context
        (mcpToolDisplayName (mcpServerNameOf server) (mcpToolName tool))
        arguments
      outputConfirmApproval output
    KillJob {} -> do
      outputPresent output (PresentToolLabel context "job_kill")
      outputConfirmApproval output
    _ -> pure ToolApproved

-- | Run every action and return its result in the original order. All threads
-- are joined before an exception is rethrown, so one failed call cannot leave
-- the others running unobserved.
mapConcurrentlyOrdered :: forall a. [IO a] -> IO [a]
mapConcurrentlyOrdered actions = do
  slots <-
    forM actions $ \action -> do
      slot <- newEmptyMVar
      _ <- forkIO $ do
        outcome <- try action :: IO (Either SomeException a)
        putMVar slot outcome
      pure slot
  outcomes <- mapM takeMVar slots
  mapM (either throwIO pure) outcomes

-- | Run a command the model is already allowed to execute and display it.
executeShellTool
  :: Output
  -> Bool
  -> FilePath
  -> String
  -> IO (Either String String)
executeShellTool output showOutput workingDirectory command = do
  result <- runShellCommandCaptured workingDirectory command
  case result of
    Left message -> pure (Left message)
    Right captured -> do
      when showOutput (outputPresent output (PresentCapturedOutput captured))
      pure (Right (capturedOutputText captured))
