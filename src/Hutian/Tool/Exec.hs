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
import Data.Aeson (Value)
import Control.Monad (forM, when)
import Data.List (intercalate)
import Hutian.Console (consoleWriteErrorLine)
import Hutian.Conversation
  ( Conversation
  , ConversationEntry (..)
  , ToolCall (..)
  , abortedToolMessage
  , appendToolResult
  )
import Hutian.Context (TurnContext (MainContext), pathPrefix)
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
  -- | The output sink is explicit so a parallel call can run a nested agent
  -- without presenting its live output.
  , toolRuntimeSubagent :: Output -> SubagentConfig -> String -> IO (Either String String)
  , toolRuntimeHandler :: Output -> String -> String -> HandlerConfig -> String -> IO (Either String String)
  }

-- | Run each requested call in order with a shell-only policy. This preserves
-- the shell tool entry point used by tests and direct callers.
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

-- | Run each requested call in order using the full tool configuration. Once a
-- call aborts the turn, the remaining calls get an error result instead of
-- running.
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

runToolCallsPlanned
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> Conversation
  -> [ToolCall]
  -> IO (ToolRun, Conversation)
runToolCallsPlanned planner runtime = go ToolsCompleted
  where
    go status conversation [] = pure (status, conversation)
    go ToolsAborted conversation (call : rest) = do
      let displayName = planDisplayName (planner call) call
      recordTool runtime
        (TranscriptToolRequest (toolRuntimeContext runtime) displayName call)
      recordTool runtime
        ( TranscriptToolResult
            (toolRuntimeContext runtime)
            (ToolResult (toolCallId call) displayName ToolFailed abortedToolMessage)
        )
      go ToolsAborted (appendToolResult (toolCallId call) abortedToolMessage conversation) rest
    go ToolsCompleted conversation (call : rest) = do
      (status, conversation') <- runToolCall planner runtime conversation call
      go status conversation' rest

runToolCall
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> Conversation
  -> ToolCall
  -> IO (ToolRun, Conversation)
runToolCall planner runtime conversation call =
  runToolCallWithPlan planner runtime conversation call (planner call)

runToolCallWithPlan
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> Conversation
  -> ToolCall
  -> ToolPlan
  -> IO (ToolRun, Conversation)
runToolCallWithPlan planner runtime conversation call plan = do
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
    describeAction action =
      case action of
        RunShell _ command ->
          present (PresentToolCommand context (toolCallName call) command)
        FetchUrl url ->
          present (PresentToolCommand context "webfetch" url)
        CallMcp server tool arguments ->
          presentMcpArguments
            output
            context
            (mcpToolDisplayName (mcpServerNameOf server) (mcpToolName tool))
            arguments
        ListJobs -> present (PresentToolLabel context "jobs")
        ReadJobOutput {} -> present (PresentToolLabel context "job_output")
        KillJob {} -> present (PresentToolLabel context "job_kill")
        RunSubagent {} -> pure ()
        Parallel {} -> present (PresentToolLabel context "parallel")

    confirmAction = confirmActionFor output context "" call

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
        Parallel calls -> runParallelAction calls

    runParallelAction calls = do
      (status, text) <- runParallelTool planner runtime calls
      case status of
        ToolsAborted -> aborted
        ToolsCompleted -> do
          present (PresentResultLabel context "parallel" ToolOutput)
          when showOutputBody (present (PresentTextBlock text))
          finishRaw text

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

-- | Ask for one action's approval. The normal executor and the parallel
-- executor share this, so a batched call is approved exactly like a direct one.
-- The prefix nests the label of a batched call under the parallel tool.
confirmActionFor :: Output -> TurnContext -> String -> ToolCall -> ToolAction -> IO ToolApproval
confirmActionFor output context prefix call action =
  case action of
    RunShell _ command ->
      outputConfirmToolCommand output context (prefix ++ toolCallName call) command
    FetchUrl url ->
      outputConfirmToolCommand output context (prefix ++ "webfetch") url
    CallMcp server tool arguments -> do
      presentMcpArguments
        output
        context
        (prefix ++ mcpToolDisplayName (mcpServerNameOf server) (mcpToolName tool))
        arguments
      outputConfirmApproval output
    KillJob {} -> do
      outputPresent output (PresentToolLabel context (prefix ++ "job_kill"))
      outputConfirmApproval output
    _ -> pure ToolApproved

-- | One planned call in a parallel batch and the decision collected for it.
data ParallelItem = ParallelItem
  { parallelItemCall :: ToolCall
  , parallelItemPlan :: ToolPlan
  , parallelItemDecision :: Maybe ToolApproval
  }

-- | The label prefix for a call nested under the parallel tool.
parallelPrefix :: String
parallelPrefix = "parallel."

-- | Run a parallel batch. Approvals are collected before any call starts, so
-- prompts cannot race. A refused or denied call becomes an error entry in its
-- own slot; an aborted approval aborts the whole batch.
runParallelTool
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> [ToolCall]
  -> IO (ToolRun, String)
runParallelTool planner runtime calls = do
  let output = toolRuntimeOutput runtime
      context = toolRuntimeContext runtime
  items <-
    forM calls $ \inner -> do
      let plan = planner inner
      decision <-
        case plan of
          PlanExecute AskUser action ->
            Just <$> confirmActionFor output context parallelPrefix inner action
          _ -> pure Nothing
      pure
        ParallelItem
          { parallelItemCall = inner
          , parallelItemPlan = plan
          , parallelItemDecision = decision
          }
  if any ((== Just ToolAborted) . parallelItemDecision) items
    then pure (ToolsAborted, "")
    else do
      mapM_ (previewParallelCall output context) items
      results <-
        mapConcurrentlyOrdered
          (map (runParallelCall planner runtime) items)
      pure (ToolsCompleted, parallelResultText results)

-- | Show an automatic call before the batch starts so the reader can see what
-- runs. Calls that needed approval were already shown by the approval prompt.
previewParallelCall :: Output -> TurnContext -> ParallelItem -> IO ()
previewParallelCall output context item =
  case (parallelItemDecision item, parallelItemPlan item) of
    (Nothing, PlanExecute _ action) -> present action
    _ -> pure ()
  where
    call = parallelItemCall item
    present action =
      case action of
        RunShell _ command ->
          outputPresent
            output
            (PresentToolCommand context (parallelPrefix ++ toolCallName call) command)
        FetchUrl url ->
          outputPresent
            output
            (PresentToolCommand context (parallelPrefix ++ "webfetch") url)
        CallMcp server tool arguments ->
          presentMcpArguments
            output
            context
            ( parallelPrefix
                ++ mcpToolDisplayName (mcpServerNameOf server) (mcpToolName tool)
            )
            arguments
        ListJobs ->
          outputPresent output (PresentToolLabel context (parallelPrefix ++ "jobs"))
        ReadJobOutput {} ->
          outputPresent
            output
            (PresentToolLabel context (parallelPrefix ++ "job_output"))
        KillJob {} ->
          outputPresent output (PresentToolLabel context (parallelPrefix ++ "job_kill"))
        RunSubagent agent prompt ->
          outputPresent
            output
            ( PresentSubagentPrompt
                ( pathPrefix context
                    ++ parallelPrefix
                    ++ subagentName agent
                    ++ ".ask"
                )
                prompt
            )
        Parallel {} -> pure ()

-- | Run one inner call with its already-collected approval decision. Live
-- presentation is suppressed; the outer call prints the ordered results after
-- every nested call has finished.
runParallelCall
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> ParallelItem
  -> IO (String, String)
runParallelCall planner runtime item = do
  let inner = parallelItemCall item
      plan = parallelItemPlan item
      innerRuntime =
        runtime
          { toolRuntimeOutput = approvalOutput (parallelItemDecision item)
          }
      displayName = planDisplayName plan inner
  outcome <-
    try
      ( do
          (_, conversation) <-
            runToolCallWithPlan
              planner
              innerRuntime
              []
              inner
              plan
          pure (parallelCallText inner conversation)
      )
      :: IO (Either SomeException String)
  pure
    ( displayName
    , either
        (\exception -> "tool error: " ++ displayException exception)
        id
        outcome
    )
  where
    approvalOutput (Just approval) =
      silentOutput
        { outputConfirmToolCommand = \_ _ _ -> pure approval
        , outputConfirmApproval = pure approval
        }
    approvalOutput Nothing = silentOutput

parallelCallText :: ToolCall -> Conversation -> String
parallelCallText call conversation =
  case [text | ToolResultEntry callId text <- conversation, callId == toolCallId call] of
    text : _ -> text
    [] -> "tool error: parallel call produced no result"

-- | One labelled block per call, in request order. The label says "Result" and
-- names the call, so it cannot be mistaken for a list marker in the tool output.
parallelResultText :: [(String, String)] -> String
parallelResultText = intercalate "\n" . zipWith one [1 :: Int ..]
  where
    one index (name, text) =
      "Result " ++ show index ++ " (" ++ name ++ "):\n" ++ withNewline text
    withNewline text
      | null text = "(no output)\n"
      | last text == '\n' = text
      | otherwise = text ++ "\n"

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
