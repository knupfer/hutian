{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Terminal-side execution of model tool calls. Planning is pure and lives in
-- "Hutian.Tool"; this module only carries out the resulting plan.
module Hutian.Tool.Exec
  ( ToolRuntime (..)
  , ToolRun (..)
  , runToolCallsWith
  ) where

import Control.Concurrent (forkIO, killThread)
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
  , readTQueue
  , readTVar
  , retry
  , takeTMVar
  , tryPutTMVar
  , tryReadTQueue
  , writeTQueue
  , writeTVar
  )
import Control.Exception (finally, onException)
import Control.Monad (forM, replicateM, when)
import Data.Aeson (Value)
import Data.Maybe (isJust)
import Hutian.Conversation
  ( Conversation
  , ToolCall (..)
  , abortedToolMessage
  , appendToolResult
  , appendUserWithImages
  )
import Hutian.Context (TurnContext)
import Hutian.Http.Client (HttpClient)
import Hutian.Http.Error (trySync)
import Hutian.Image (imageMarker, loadImageAttachmentNamed)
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
  )
import Hutian.Mcp.Protocol (mcpErrorText, mcpToolDisplayName)
import Hutian.Output
  ( Output (..)
  , OutputEvent (..)
  )
import Hutian.Render
  ( OutputKind (..)
  , ToolApproval (..)
  , trailingNewline
  )
import Hutian.Shell
  ( CapturedOutput (..)
  , capturedOutputText
  , capturedStreamsText
  , runShellCommandCapturedFor
  )
import Hutian.Tool
  ( Approval (..)
  , CommandMode (..)
  , ToolAction (..)
  , ToolPlan (..)
  , ToolRun (..)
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
  ( limitResultText
  , limitResultTextRetained
  )
import Hutian.Transcript
  ( ToolOutcome (..)
  , ToolResult (..)
  , TranscriptEvent (..)
  )
import Hutian.Web (fetchImage, fetchResultText, fetchUrl)
import Hutian.Verbosity
  ( RenderMode (..)
  , Verbosity (..)
  , outputBodyVisible
  , renderMode
  )
import System.FilePath (isAbsolute, (</>))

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
  , toolRuntimeHttp :: HttpClient
  , -- | Whether the configured endpoint can carry image content parts.
    toolRuntimeImageSupport :: Bool
  -- | Structured recording, independent of what the terminal displays. The
  -- recorder callback lets a batched call queue events for ordered replay.
  , toolRuntimeRecord :: TranscriptEvent -> IO ()
  -- | The output sink is explicit so a batched call can queue a nested agent's
  -- output and present it when the call reaches the front.
  , toolRuntimeSubagent :: Output -> (TranscriptEvent -> IO ()) -> SubagentConfig -> String -> IO (Either String String)
  , toolRuntimeHandler :: Output -> (TranscriptEvent -> IO ()) -> String -> String -> HandlerConfig -> String -> IO (Either String String)
  }

-- | Run the requested calls using the full tool configuration. A turn's calls
-- run concurrently, but their output and results keep the request order.
runToolCallsWith :: ToolRuntime -> ToolCatalog -> Conversation -> [ToolCall] -> IO (ToolRun, Conversation)
runToolCallsWith runtime catalog =
  runToolCallsPlanned (planToolWith catalog) runtime

recordTool :: ToolRuntime -> TranscriptEvent -> IO ()
recordTool = toolRuntimeRecord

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
  | QueuedTranscript TranscriptEvent
  | QueuedAskCommand TurnContext String String (TMVar ToolApproval)
  | QueuedAskApproval (TMVar ToolApproval)

-- | One call's outcome, kept next to its request while the batch is presented.
data BatchOutcome = BatchOutcome
  { batchOutcomeCall :: ToolCall
  , batchOutcomeResult :: Either String (ToolRun, Conversation)
  , batchOutcomeAborted :: Bool
  }

-- | The queued output for one call and the slot its outcome is delivered in.
type BatchWorker = (CallQueue, TMVar BatchOutcome)

-- | One call waiting for a pool worker.
data BatchJob = BatchJob
  { batchJobCall :: ToolCall
  , batchJobQueue :: CallQueue
  , batchJobResult :: TMVar BatchOutcome
  }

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
-- order. A fixed worker pool bounds the number of calls that can run at once;
-- the rest wait in the job queue. Each call records its own result, and the
-- conversation receives them in the order the requests were made.
runToolCallBatch
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> Conversation
  -> [ToolCall]
  -> IO (ToolRun, Conversation)
runToolCallBatch planner runtime conversation calls = do
  jobs <- newTQueueIO
  workers <- forM calls $ \call -> do
    queue <- newCallQueue
    result <- newEmptyTMVarIO
    atomically (writeTQueue jobs (BatchJob call queue result))
    pure (queue, result)
  -- Never start more workers than there are calls: extra workers would only
  -- block on the queue until the presenter finishes and the pool is stopped.
  pool <-
    replicateM
      (min maxConcurrentBatchCalls (length calls))
      (forkIO (runBatchJobPool planner runtime jobs))
  let stopPool = mapM_ killThread pool
  outcomes <-
    presentBatch
      (toolRuntimeRecord runtime)
      (toolRuntimeOutput runtime)
      workers
      `onException` stopPool
  stopPool
  let conversation' = foldl appendBatchOutcome conversation outcomes
      status
        | any outcomeAborted outcomes = ToolsAborted
        | otherwise = ToolsCompleted
  pure (status, conversation')

-- | How many batch calls may execute at once. The queue keeps request order, so
-- the head call is always among the first workers to start even when later
-- calls block on approvals.
maxConcurrentBatchCalls :: Int
maxConcurrentBatchCalls = 8

-- | One worker drains the job queue until the presenter stops it. A job killed
-- by an asynchronous exception still publishes an aborted outcome, so the
-- presenter cannot wait forever.
runBatchJobPool
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> TQueue BatchJob
  -> IO ()
runBatchJobPool planner runtime jobs = do
  job <- atomically (readTQueue jobs)
  runBatchWorker
    planner
    runtime
    (batchJobQueue job)
    (batchJobResult job)
    (batchJobCall job)
    `onException` abortBatchWorker
      planner
      runtime
      (batchJobQueue job)
      (batchJobResult job)
      (batchJobCall job)
  runBatchJobPool planner runtime jobs

-- | Deliver an aborted outcome if a worker died before it could publish one.
-- This is the asynchronous-exception path: 'trySync' in the worker deliberately
-- rethrows cancellation, but the presenter must still be released.
abortBatchWorker
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> CallQueue
  -> TMVar BatchOutcome
  -> ToolCall
  -> IO ()
abortBatchWorker planner runtime queue result call = do
  inserted <-
    atomically
      ( tryPutTMVar
          result
          (BatchOutcome call (Left abortedToolMessage) True)
      )
  when inserted $ do
    recordTool
      runtime {toolRuntimeRecord = enqueueEvent queue . QueuedTranscript}
      ( TranscriptToolResult
          (toolRuntimeContext runtime)
          ( ToolResult
              (toolCallId call)
              (planDisplayName (planner call) call)
              ToolFailed
              abortedToolMessage
          )
      )
      `finally` atomically (writeTVar (callQueueDone queue) True)

-- | Run one call on its own thread. Its output goes to its queue, and the
-- presenter replays it when the call reaches the front. A synchronous exception
-- becomes an ordered diagnostic plus a recorded result; asynchronous exceptions
-- are left to the worker finalizer.
runBatchWorker
  :: (ToolCall -> ToolPlan)
  -> ToolRuntime
  -> CallQueue
  -> TMVar BatchOutcome
  -> ToolCall
  -> IO ()
runBatchWorker planner runtime queue result call = do
  let plan = planner call
      recordIntoQueue = enqueueEvent queue . QueuedTranscript
      innerRuntime =
        runtime
          { toolRuntimeOutput = queuedOutput queue
          , toolRuntimeRecord = recordIntoQueue
          }
  -- Starting from an empty conversation leaves exactly this call's result in
  -- the returned conversation, so the presenter can append results in request
  -- order without copying the shared prefix for every call.
  outcome <-
    trySync (runToolCallWithPlan innerRuntime [] call plan)
  case outcome of
    Left message -> do
      let toolMessage = toolError message
      recordTool innerRuntime
        ( TranscriptToolResult
            (toolRuntimeContext runtime)
            ( ToolResult
                (toolCallId call)
                (planDisplayName plan call)
                ToolFailed
                toolMessage
            )
        )
      enqueueEvent queue (QueuedDiagnostic toolMessage)
    Right _ -> pure ()
  atomically (writeTVar (callQueueDone queue) True)
  atomically
    ( putTMVar
        result
        ( BatchOutcome
            call
            (either (Left . toolError) Right outcome)
            False
        )
    )

-- | Replay the calls in request order and collect their outcomes. Once a call
-- aborts the turn, the rest of the batch is drained without presentation and
-- its approval questions are answered with 'ToolAborted'; the calls themselves
-- still finish because they already started. A presentation failure abandons
-- the queues so no worker is left blocked on an approval that can never be
-- shown.
presentBatch :: (TranscriptEvent -> IO ()) -> Output -> [BatchWorker] -> IO [BatchOutcome]
presentBatch recordTranscript baseOutput workers =
  presentAll False workers `onException` mapM_ (abandonQueue . fst) workers
  where
    presentAll _ [] = pure []
    presentAll aborted ((queue, result) : rest) = do
      replayCall recordTranscript baseOutput aborted queue
      outcome <- atomically (takeTMVar result)
      (outcome :) <$> presentAll (aborted || outcomeAborted outcome) rest

-- | Replay one call's queued events. The head call's output appears as it is
-- produced; the other calls wait here in request order. Once the turn is
-- aborted, the rest of the batch is drained silently, but transcript events are
-- still recorded so the structured history has a result for every request.
replayCall :: (TranscriptEvent -> IO ()) -> Output -> Bool -> CallQueue -> IO ()
replayCall recordTranscript baseOutput aborted queue = go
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
    handle (QueuedTranscript event) =
      recordTranscript event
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
  batchOutcomeAborted outcome
    || case batchOutcomeResult outcome of
      Right (ToolsAborted, _) -> True
      _ -> False

-- | Add one call's result in request order. An aborted call gets the standard
-- abort result; a synchronous failure gets its error text; successful calls
-- append exactly what they produced.
appendBatchOutcome :: Conversation -> BatchOutcome -> Conversation
appendBatchOutcome current outcome
  | batchOutcomeAborted outcome =
      appendToolResult
        (toolCallId (batchOutcomeCall outcome))
        abortedToolMessage
        current
  | otherwise =
      case batchOutcomeResult outcome of
        Right (_, produced) -> current ++ produced
        Left message ->
          appendToolResult
            (toolCallId (batchOutcomeCall outcome))
            message
            current

-- | The presentation and approval behavior for one action. Building it from the
-- action in one exhaustive match keeps the planner, terminal prompts, and
-- denial text from disagreeing when an action is added.
data ActionPresentation = ActionPresentation
  { actionStart :: IO ()
  , actionConfirm :: IO ToolApproval
  , actionDenial :: String
  }

actionPresentation :: Output -> TurnContext -> ToolCall -> ToolAction -> ActionPresentation
actionPresentation output context call action =
  case action of
    RunShell _ command ->
      let name = toolCallName call
       in ActionPresentation
            { actionStart = present (PresentToolCommand context name command)
            , actionConfirm = outputConfirmToolCommand output context name command
            , actionDenial = denial "the shell command"
            }
    FetchUrl url ->
      ActionPresentation
        { actionStart = present (PresentToolCommand context "webfetch" url)
        , actionConfirm = outputConfirmToolCommand output context "webfetch" url
        , actionDenial = denial "webfetch"
        }
    ViewImage path ->
      ActionPresentation
        { actionStart = present (PresentToolCommand context "view_image" path)
        , actionConfirm = outputConfirmToolCommand output context "view_image" path
        , actionDenial = denial "viewing the image"
        }
    CallMcp server tool arguments ->
      let displayName = mcpToolDisplayName (mcpServerNameOf server) (mcpToolName tool)
          start = presentMcpArguments output context displayName arguments
       in ActionPresentation
            { actionStart = start
            , actionConfirm = start >> outputConfirmApproval output
            , actionDenial = denial "MCP tool call"
            }
    ListJobs ->
      let start = present (PresentToolLabel context "jobs")
       in ActionPresentation
            { actionStart = start
            , actionConfirm = start >> outputConfirmApproval output
            , actionDenial = denial "listing jobs"
            }
    ReadJobOutput {} ->
      let start = present (PresentToolLabel context "job_output")
       in ActionPresentation
            { actionStart = start
            , actionConfirm = start >> outputConfirmApproval output
            , actionDenial = denial "reading job output"
            }
    KillJob {} ->
      let start = present (PresentToolLabel context "job_kill")
       in ActionPresentation
            { actionStart = start
            , actionConfirm = start >> outputConfirmApproval output
            , actionDenial = denial "stopping the job"
            }
    RunSubagent {} ->
      ActionPresentation
        { actionStart = pure ()
        , actionConfirm = outputConfirmApproval output
        , actionDenial = denial "running the subagent"
        }
  where
    present = outputPresent output
    denial text = toolError ("the user did not approve " ++ text)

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
      let presentation = actionPresentation output context call action
      decision <-
        case approval of
          RunNow -> actionStart presentation >> pure ToolApproved
          AskUser -> actionConfirm presentation
      -- Only an interactive approval has a decision worth recording. RunNow is
      -- the policy's automatic path, not a user response.
      case approval of
        AskUser ->
          recordTool runtime (TranscriptToolDecision context (toolCallId call) decision)
        RunNow -> pure ()
      case decision of
        ToolApproved -> executeAction action
        ToolDenied -> finishFailure (actionDenial presentation)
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

    finishWith outcome run diagnostic =
      finishWithImages outcome run diagnostic []

    finishWithImages outcome run diagnostic images message = do
      when diagnostic (outputDiagnostic output message)
      recordToolResult outcome message
      let withResult =
            appendToolResult (toolCallId call) message conversation
          withImages
            | null images = withResult
            | otherwise = appendUserWithImages "" images withResult
      pure (run, withImages)

    aborted = finishWith ToolFailed ToolsAborted False abortedToolMessage

    finishError = finishWith ToolFailed ToolsCompleted True

    -- | A failed result that is not copied to the diagnostics stream: a
    -- refusal, a server-reported tool error, or a result whose text already
    -- contains the output.
    finishFailure = finishWith ToolFailed ToolsCompleted False

    finishFailureWith =
      finishWithImages ToolFailed ToolsCompleted False

    finishRaw = finishWith ToolSucceeded ToolsCompleted False

    finishRawWith =
      finishWithImages ToolSucceeded ToolsCompleted False

    recordToolResult outcome message =
      recordTool runtime
        ( TranscriptToolResult
            context
            (ToolResult (toolCallId call) transcriptName outcome message)
        )

    finishResult handlerConfig serverName toolName raw images =
      case handlerConfig of
        Nothing -> finishRawWith images raw
        Just config -> do
          result <-
            outputSubagentCursor output
              ( toolRuntimeHandler
                  runtime
                  output
                  (toolRuntimeRecord runtime)
                  serverName
                  toolName
                  config
                  raw
              )
          case result of
            Left message -> finishError message
            Right answer -> do
              -- The handler answer replaces the raw result, so it is also the
              -- tool result recorded in the transcript and is subject to the
              -- same model-visible budget.
              (text, _) <- limitResult runtime answer
              finishWithImages ToolSucceeded ToolsCompleted False images text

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
        ViewImage path -> runViewImageTool path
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
      result <- fetchUrl (toolRuntimeHttp runtime) url
      case result of
        Left message -> finishError message
        Right fetched -> do
          let maybeImage = fetchImage fetched
              images
                | toolRuntimeImageSupport runtime = maybe [] pure maybeImage
                | otherwise = []
              omitted
                | null images && isJust maybeImage =
                    "\n[image omitted: the completion endpoint cannot carry images]"
                | otherwise = ""
          (text, _) <- limitResult runtime (fetchResultText fetched ++ omitted)
          when showOutputBody (present (PresentTextBlock text))
          finishRawWith images text

    runViewImageTool path = do
      present (PresentResultLabel context "view_image" ToolOutput)
      if not (toolRuntimeImageSupport runtime)
        then finishError "the completion endpoint cannot carry images; use /v1/chat/completions"
        else do
          let resolved
                | isAbsolute path = path
                | otherwise = workingDirectory </> path
          result <- loadImageAttachmentNamed path resolved
          case result of
            Left message -> finishError message
            Right image -> do
              let marker = imageMarker image
              when showOutputBody (present (PresentGrayLine marker))
              finishRawWith [image] marker

    runSubagentTool agent prompt = do
      result <-
        outputSubagentCursor
          output
          (toolRuntimeSubagent runtime output (toolRuntimeRecord runtime) agent prompt)
      case result of
        Left message -> finishError message
        Right answer -> do
          (text, _) <- limitResult runtime answer
          finishRaw text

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
          let (raw, rawImages) =
                case outcome of
                  McpToolSucceeded text attached -> (text, attached)
                  McpToolFailed text attached -> (text, attached)
              images
                | toolRuntimeImageSupport runtime = rawImages
                | otherwise = []
              omitted
                | null images && not (null rawImages) =
                    "\n[images omitted: the completion endpoint cannot carry images]"
                | otherwise = ""
          (formatted, _) <-
            limitResult runtime (trailingNewline raw ++ omitted)
          let presentRaw = do
                present (PresentResultLabel context displayName ToolOutput)
                when showOutputBody (present (PresentTextBlock formatted))
          -- A server-reported tool error is a failed tool result, not a
          -- successful result to summarize. It bypasses the result handler and
          -- is recorded as failed.
          case outcome of
            McpToolFailed _ _ -> do
              presentRaw
              finishFailureWith images formatted
            McpToolSucceeded _ _ -> do
              case handlerConfig of
                Nothing -> presentRaw
                Just _ -> pure ()
              finishResult handlerConfig serverName localName formatted images

-- | Show an MCP call's arguments before it runs or before it is approved.
presentMcpArguments :: Output -> TurnContext -> String -> Value -> IO ()
presentMcpArguments output context displayName arguments =
  outputPresent
    output
    (PresentToolArguments context displayName (jsonText arguments))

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

