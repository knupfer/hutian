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

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
  ( STM
  , TMVar
  , TQueue
  , TVar
  , atomically
  , newEmptyTMVarIO
  , newTQueueIO
  , newTVarIO
  , orElse
  , putTMVar
  , readTVar
  , retry
  , takeTMVar
  , tryReadTQueue
  , writeTQueue
  , writeTVar
  )
import Control.Exception
  ( SomeException
  , displayException
  , onException
  , try
  )
import Control.Monad (forM, when)
import Data.Aeson (Value)
import Hutian.Conversation
  ( Conversation
  , ToolCall (..)
  , abortedToolMessage
  , appendToolResult
  )
import Hutian.Context (TurnContext (MainContext))
import Hutian.Interrupt (InterruptFlag, raceInterruptWith)
import Hutian.Json (jsonText)
import Hutian.Jobs
  ( jobKillResult
  , jobListResult
  , jobOutputResult
  , jobStartedLine
  )
import Hutian.Jobs.Runtime
  ( JobRuntime
  , jobSessionDirectory
  , killJob
  , listJobs
  , readJobOutput
  , startJob
  )
import Hutian.Mcp
  ( McpSessionCache
  , McpToolOutcome (..)
  , callMcpToolWithSessions
  , newMcpSessionCache
  )
import Hutian.Mcp.Protocol (mcpErrorText, mcpToolDisplayName)
import Hutian.Output
  ( Output (..)
  , OutputEvent (..)
  , interactiveOutput
  )
import Hutian.Policy (ToolPolicy)
import Hutian.Render
  ( OutputKind (..)
  , ToolApproval (..)
  , trailingNewline
  )
import Hutian.Shell
  ( CapturedOutput (..)
  , capturedOutputText
  , capturedStreamsText
  , defaultShellTimeoutSeconds
  , runShellCommandCapturedFor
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
import Hutian.Tool.Error (toolError)
import Hutian.Tool.ResultText
  ( defaultMaxToolResultBytes
  , limitResultText
  , limitResultTextRetained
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

-- | One captured foreground command.
data ShellResult = ShellResult
  { shellResultOutput :: CapturedOutput
  , shellResultText :: String
  , shellResultTimedOut :: Bool
  }

-- | The effects a tool run can reach. 'toolRuntimeContext' selects the main or
-- subagent palette. The callbacks keep the executor independent of the model
-- loop that runs a subagent or a tool-result handler.
data ToolRuntime = ToolRuntime
  { toolRuntimeJobs :: JobRuntime
  , toolRuntimeWorkingDirectory :: FilePath
  , toolRuntimeContext :: TurnContext
  , toolRuntimeVerbosity :: Verbosity
  -- | The byte budget for one model-visible tool result.
  , toolRuntimeMaxToolResultBytes :: Int
  -- | The limit for one foreground shell command, in seconds.
  , toolRuntimeShellTimeoutSeconds :: Int
  -- | The interrupt flag, when the caller can be cancelled.
  , toolRuntimeInterrupt :: Maybe InterruptFlag
  -- | How calls, results, and approval questions are presented.
  , toolRuntimeOutput :: Output
  , toolRuntimeMcpSessions :: McpSessionCache
  -- | Structured recording, independent of what the terminal displays.
  , toolRuntimeTranscript :: Maybe Transcript
  -- | The output sink is explicit so a batched call can queue a nested agent's
  -- output and present it when the call reaches the front.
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
      , toolRuntimeMaxToolResultBytes = defaultMaxToolResultBytes
      , toolRuntimeShellTimeoutSeconds = defaultShellTimeoutSeconds
      , toolRuntimeInterrupt = Nothing
      , toolRuntimeOutput = interactiveOutput
      , toolRuntimeMcpSessions = mcpSessions
      , toolRuntimeTranscript = Nothing
      , toolRuntimeSubagent = \_ _ _ ->
          pure (Left (toolError "the model subagent tools are disabled"))
      , toolRuntimeHandler = \_ _ _ _ _ ->
          pure (Left (toolError "the model result handler is disabled"))
      }
    conversation
    calls

-- | Run the requested calls using the full tool configuration. A turn's calls
-- run concurrently, but their output and results keep the request order.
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

-- | Dispatch a turn's calls. One call keeps the live path; a batch runs every
-- call concurrently but presents their output in request order, so the
-- terminal still looks like a serial run.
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

-- | A batched call's queued presentation. Later calls fill their queue while
-- the presenter replays the head call, so nothing reaches the terminal out of
-- request order and the transcript stays append only.
data CallQueue = CallQueue
  { callQueueEvents :: TQueue QueuedEvent
  , callQueueDone :: TVar Bool
  , callQueueAbandoned :: TVar Bool
  }

-- | One queued presentation event. An approval question blocks the call's own
-- thread until the presenter reaches it, which keeps prompts in call order
-- without stalling the other calls.
data QueuedEvent
  = QueuedPresent OutputEvent
  | QueuedDiagnostic String
  | QueuedAskCommand TurnContext String String (TMVar ToolApproval)
  | QueuedAskApproval (TMVar ToolApproval)

-- | One call's outcome, kept next to its request while the batch is presented.
data BatchOutcome = BatchOutcome
  { batchOutcomeCall :: ToolCall
  , batchOutcomeResult :: Either SomeException (ToolRun, Conversation)
  }

-- | The queued output for one call and the slot its outcome is delivered in.
type BatchWorker = (CallQueue, TMVar BatchOutcome)

newCallQueue :: IO CallQueue
newCallQueue =
  CallQueue <$> newTQueueIO <*> newTVarIO False <*> newTVarIO False

enqueueEvent :: CallQueue -> QueuedEvent -> IO ()
enqueueEvent queue event =
  atomically (writeTQueue (callQueueEvents queue) event)

-- | The output a batched call runs with. Presentation and diagnostics are
-- queued; approval questions block until the presenter shows them. An abandoned
-- batch answers them with 'ToolAborted' so no worker is left waiting.
queuedOutput :: CallQueue -> Output
queuedOutput queue =
  Output
    { outputPresent = enqueueEvent queue . QueuedPresent
    , outputSubagentCursor = id
    , outputConfirmToolCommand = \context name command ->
        ask (QueuedAskCommand context name command)
    , outputConfirmApproval = ask QueuedAskApproval
    , outputDiagnostic = enqueueEvent queue . QueuedDiagnostic
    }
  where
    ask make = do
      answer <- newEmptyTMVarIO
      enqueueEvent queue (make answer)
      atomically
        ( takeTMVar answer
            `orElse` do
              abandoned <- readTVar (callQueueAbandoned queue)
              if abandoned then pure ToolAborted else retry
        )

-- | Run every call in one turn concurrently and replay their output in request
-- order. Each call records its own result, and the conversation receives them
-- in the order the requests were made.
runToolCallBatch
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> Conversation
  -> [ToolCall]
  -> IO (ToolRun, Conversation)
runToolCallBatch planner runtime conversation calls = do
  workers <- forM calls $ \call -> do
    queue <- newCallQueue
    result <- newEmptyTMVarIO
    _ <- forkIO (runBatchWorker planner runtime queue result call)
    pure (queue, result)
  outcomes <- presentBatch (toolRuntimeOutput runtime) workers
  let conversation' = foldl appendBatchOutcome conversation outcomes
      status
        | any outcomeAborted outcomes = ToolsAborted
        | otherwise = ToolsCompleted
  pure (status, conversation')

-- | Run one call on its own thread. Its output goes to its queue, and the
-- presenter replays it when the call reaches the front. An exception becomes an
-- ordered diagnostic plus a recorded and returned result.
runBatchWorker
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> CallQueue
  -> TMVar BatchOutcome
  -> ToolCall
  -> IO ()
runBatchWorker planner runtime queue result call = do
  let plan = planner call
      innerRuntime = runtime {toolRuntimeOutput = queuedOutput queue}
  -- Starting from an empty conversation leaves exactly this call's result in
  -- the returned conversation, so the presenter can append results in request
  -- order without copying the shared prefix for every call.
  outcome <-
    try (runToolCallWithPlan innerRuntime [] call plan)
      :: IO (Either SomeException (ToolRun, Conversation))
  case outcome of
    Left exception -> do
      let message = exceptionMessage exception
      recordTool runtime
        ( TranscriptToolResult
            (toolRuntimeContext runtime)
            ( ToolResult
                (toolCallId call)
                (planDisplayName plan call)
                ToolFailed
                message
            )
        )
      enqueueEvent queue (QueuedDiagnostic message)
    Right _ -> pure ()
  atomically (writeTVar (callQueueDone queue) True)
  atomically (putTMVar result (BatchOutcome call outcome))

-- | Replay the calls in request order and collect their outcomes. Once a call
-- aborts the turn, the rest of the batch is drained without presentation and
-- its approval questions are answered with 'ToolAborted'; the calls themselves
-- still finish because they already started. A presentation failure abandons
-- the queues so no worker is left blocked on an approval that can never be
-- shown.
presentBatch :: Output -> [BatchWorker] -> IO [BatchOutcome]
presentBatch baseOutput workers =
  presentAll False workers `onException` mapM_ (abandonQueue . fst) workers
  where
    presentAll _ [] = pure []
    presentAll aborted ((queue, result) : rest) = do
      replayCall baseOutput aborted queue
      outcome <- atomically (takeTMVar result)
      (outcome :) <$> presentAll (aborted || outcomeAborted outcome) rest

-- | Replay one call's queued events. The head call's output appears as it is
-- produced; the other calls wait here in request order. Once the turn is
-- aborted, the rest of the batch is drained silently.
replayCall :: Output -> Bool -> CallQueue -> IO ()
replayCall baseOutput aborted queue = go
  where
    go = do
      event <- atomically (nextQueuedEvent queue)
      case event of
        Nothing -> pure ()
        Just current -> handle current >> go

    handle (QueuedPresent event)
      | aborted = pure ()
      | otherwise = outputPresent baseOutput event
    handle (QueuedDiagnostic message)
      | aborted = pure ()
      | otherwise = outputDiagnostic baseOutput message
    handle (QueuedAskCommand context name command answer) =
      answerAsk answer (outputConfirmToolCommand baseOutput context name command)
    handle (QueuedAskApproval answer) =
      answerAsk answer (outputConfirmApproval baseOutput)

    answerAsk answer request
      | aborted = atomically (putTMVar answer ToolAborted)
      | otherwise = request >>= atomically . putTMVar answer

-- | The next queued event, or 'Nothing' once the call has finished and its
-- queue is empty. Waiting on both the queue and the done flag keeps the
-- presenter from missing events that arrive just before completion.
nextQueuedEvent :: CallQueue -> STM (Maybe QueuedEvent)
nextQueuedEvent queue = do
  event <- tryReadTQueue (callQueueEvents queue)
  case event of
    Just current -> pure (Just current)
    Nothing -> do
      done <- readTVar (callQueueDone queue)
      if done then pure Nothing else retry

-- | Release a worker waiting for an approval that the presenter will not show.
abandonQueue :: CallQueue -> IO ()
abandonQueue queue = atomically (writeTVar (callQueueAbandoned queue) True)

-- | Whether a call stopped its turn, so later approval questions must not be
-- shown.
outcomeAborted :: BatchOutcome -> Bool
outcomeAborted outcome =
  case batchOutcomeResult outcome of
    Right (ToolsAborted, _) -> True
    _ -> False

-- | Add one call's result in request order. A call that threw still gets a
-- result, so the model has an answer for every request it made.
appendBatchOutcome :: Conversation -> BatchOutcome -> Conversation
appendBatchOutcome current outcome =
  case batchOutcomeResult outcome of
    Right (_, produced) -> current ++ produced
    Left exception ->
      appendToolResult
        (toolCallId (batchOutcomeCall outcome))
        (exceptionMessage exception)
        current

exceptionMessage :: SomeException -> String
exceptionMessage = toolError . displayException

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
    PlanRefuse message -> finishFailure message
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
        ToolDenied -> finishFailure (deniedMessage action)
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

    finishWith outcome run diagnostic message = do
      when diagnostic (outputDiagnostic output message)
      recordToolResult outcome message
      pure (run, appendToolResult (toolCallId call) message conversation)

    aborted = finishWith ToolFailed ToolsAborted False abortedToolMessage

    finish :: Either String String -> IO (ToolRun, Conversation)
    finish = either finishError finishRaw

    finishError = finishWith ToolFailed ToolsCompleted True

    -- | A failed result that is not copied to the diagnostics stream: a
    -- refusal, a server-reported tool error, or a result whose text already
    -- contains the output.
    finishFailure = finishWith ToolFailed ToolsCompleted False

    finishRaw = finishWith ToolSucceeded ToolsCompleted False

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
            Right answer -> do
              -- The handler answer replaces the raw result, so it is also the
              -- tool result recorded in the transcript.
              recordToolResult ToolSucceeded answer
              pure (ToolsCompleted, appendToolResult (toolCallId call) answer conversation)

    -- Show a call before it runs. Approval-capable actions show their own label
    -- inside 'confirmAction', so this only handles the immediate path.
    describeAction = presentActionStart output context call

    confirmAction = confirmActionFor output context call

    deniedMessage action =
      toolError
        ( case action of
            RunShell {} -> "the user did not approve the shell command"
            FetchUrl {} -> "the user did not approve the webfetch"
            CallMcp {} -> "the user did not approve the MCP tool call"
            KillJob {} -> "the user did not approve stopping the job"
            _ -> "the user did not approve the tool call"
        )

    executeAction action =
      case toolRuntimeInterrupt runtime of
        Nothing -> executeUninterrupted action
        Just flag -> do
          outcome <-
            raceInterruptWith "tool call terminated unexpectedly" flag (executeUninterrupted action)
          case outcome of
            Nothing -> aborted
            Just (Left message) -> finishError message
            Just (Right result) -> pure result

    executeUninterrupted action =
      case action of
        RunShell mode command -> runPlanned mode command
        ListJobs -> runJobsTool
        ReadJobOutput target requestedLines requestedWait ->
          runJobOutputTool target requestedLines requestedWait
        KillJob target -> runJobKillTool target
        FetchUrl url -> runWebfetchTool url
        RunSubagent agent prompt -> runSubagentTool agent prompt
        CallMcp server tool arguments -> runMcpTool server tool arguments

    runPlanned mode command =
      case mode of
        Foreground -> do
          present (PresentResultLabel context (toolCallName call) ToolOutput)
          result <-
            executeShellTool
              (toolRuntimeShellTimeoutSeconds runtime)
              workingDirectory
              command
          case result of
            Left message -> finishError message
            Right shellResult -> do
              let captured = shellResultOutput shellResult
                  timedOut = shellResultTimedOut shellResult
                  captureTruncated = capturedTruncated captured
                  message
                    | timedOut =
                        toolError
                          ( "command timed out after "
                              ++ show (toolRuntimeShellTimeoutSeconds runtime)
                              ++ " seconds\n"
                              ++ shellResultText shellResult
                          )
                    | otherwise = shellResultText shellResult
              (text, truncated) <-
                if captureTruncated
                  then limitResultRetained runtime message
                  else limitResult runtime message
              when showOutputBody $
                if timedOut || truncated || captureTruncated
                  then present (PresentTextBlock text)
                  else present (PresentCapturedOutput captured)
              if timedOut then finishFailure text else finishRaw text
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
      present (PresentResultLabel context "jobs" ToolOutput)
      current <- listJobs jobs
      when showOutputBody (present (PresentJobList current))
      finishRaw (jobListResult current)

    runJobOutputTool target requestedLines requestedWait = do
      present (PresentResultLabel context "job_output" ToolOutput)
      result <- readJobOutput jobs target requestedLines requestedWait
      case result of
        Left message -> finishError message
        Right (job, output', truncation) -> do
          when showOutputBody (present (PresentJobLog output' truncation))
          finishRaw (jobOutputResult job output' truncation)

    runJobKillTool target = do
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
          (text, _) <- limitResult runtime (fetchResultText fetched)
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
        Right outcome -> do
          let raw =
                case outcome of
                  McpToolSucceeded text -> text
                  McpToolFailed text -> text
          (formatted, _) <-
            limitResult runtime (trailingNewline raw)
          let presentRaw = do
                present (PresentResultLabel context displayName ToolOutput)
                when showOutputBody (present (PresentTextBlock formatted))
          -- A server-reported tool error is a failed tool result, not a
          -- successful result to summarize. It bypasses the result handler and
          -- is recorded as failed.
          case outcome of
            McpToolFailed _ -> do
              presentRaw
              finishFailure formatted
            McpToolSucceeded _ -> do
              case handlerConfig of
                Nothing -> presentRaw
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

-- | Run a command the model is already allowed to execute.
executeShellTool
  :: Int
  -> FilePath
  -> String
  -> IO (Either String ShellResult)
executeShellTool limitSeconds workingDirectory command = do
  result <- runShellCommandCapturedFor limitSeconds workingDirectory command
  pure $ case result of
    Left message -> Left message
    Right (captured, timedOut) ->
      Right
        ShellResult
          { shellResultOutput = captured
          , shellResultText =
              if timedOut
                then capturedStreamsText captured
                else capturedOutputText captured
          , shellResultTimedOut = timedOut
          }

-- | Apply the session's result budget. Large outputs are written to a private
-- file under the job session directory.
limitResult :: ToolRuntime -> String -> IO (String, Bool)
limitResult runtime =
  limitResultText
    (jobSessionDirectory (toolRuntimeJobs runtime))
    (toolRuntimeMaxToolResultBytes runtime)

-- | Apply the result budget to text whose capture already dropped older bytes.
limitResultRetained :: ToolRuntime -> String -> IO (String, Bool)
limitResultRetained runtime =
  limitResultTextRetained
    (jobSessionDirectory (toolRuntimeJobs runtime))
    (toolRuntimeMaxToolResultBytes runtime)

