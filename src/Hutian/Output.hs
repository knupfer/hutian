{-# LANGUAGE RankNTypes #-}

-- | Session presentation. Tool execution and agent announcements talk to this
-- record instead of the console directly, so a caller can queue, reorder, or
-- ignore presentation in one place. Diagnostics take the same path because they
-- must stay in call order even though the calls run concurrently.
module Hutian.Output
  ( Output (..)
  , OutputEvent (..)
  , interactiveOutput
  , silentOutput
  ) where

import Control.Monad (unless)
import Hutian.Console
  ( confirmToolApproval
  , confirmToolCommandIn
  , consoleFlush
  , consoleIsErrorInteractive
  , consoleIsInteractive
  , consoleWrite
  , consoleWriteBytes
  , consoleWriteErrorBytes
  , consoleWriteErrorLine
  , consoleWriteGrayLine
  , consoleWriteHandlerPromptIn
  , consoleWriteLine
  , consoleWriteSubagentPrompt
  , consoleWriteSystemPrompt
  , consoleWriteToolCommandIn
  , consoleWriteToolDefinitions
  , consoleWriteToolLabelIn
  , consoleWriteToolTextIn
  , printOutputLabelIn
  , withGrayOutput
  , withSubagentCursor
  )
import Hutian.Context (TurnContext)
import Hutian.Highlight (sanitizeOutput, sanitizeOutputBytes)
import Hutian.Jobs
  ( Job
  , Truncation
  , jobListResult
  , jobOutputBlock
  )
import Hutian.Render
  ( OutputKind
  , ToolApproval (..)
  , grayOutputBytes
  , grayOutputText
  , trailingNewlineBytes
  )
import Hutian.Shell
  ( CapturedChunk (..)
  , CapturedOutput (..)
  , OutputStream (..)
  )
import System.IO (hFlush, stderr)

-- | Everything the agent and tool layer may present. An event carries no
-- decisions of its own; a mode that should stay silent simply ignores it.
data OutputEvent
  = PresentChunk String
  | PresentSystemPrompt TurnContext String
  | PresentToolDefinitions TurnContext String
  | PresentSubagentPrompt String String
  | PresentHandlerPrompt TurnContext String Bool String
  | PresentToolCommand TurnContext String String
  | PresentToolArguments TurnContext String String
  | PresentToolLabel TurnContext String
  | PresentResultLabel TurnContext String OutputKind
  | PresentGrayLine String
  | PresentCapturedOutput CapturedOutput
  | PresentTextBlock String
  | PresentJobList [Job]
  | PresentJobLog String Truncation

-- | The presentation and interaction capabilities a turn needs. Approval
-- questions are part of the capability rather than the caller's decision: a
-- silent output denies them without showing anything. Diagnostics are a
-- separate channel so a concurrent turn can keep them in order without
-- silencing them.
data Output = Output
  { outputPresent :: OutputEvent -> IO ()
  -- | Failure and error lines. They travel with presentation so a concurrent
  -- turn can keep them in request order.
  , outputDiagnostic :: String -> IO ()
  , outputSubagentCursor :: forall a. IO a -> IO a
  , outputConfirmToolCommand :: TurnContext -> String -> String -> IO ToolApproval
  , outputConfirmApproval :: IO ToolApproval
  }

-- | Draw every event on the terminal and ask the user for approvals.
interactiveOutput :: Output
interactiveOutput =
  Output
    { outputPresent = presentInteractive
    , outputDiagnostic = consoleWriteErrorLine
    , outputSubagentCursor = withSubagentCursor
    , outputConfirmToolCommand = confirmToolCommandIn
    , outputConfirmApproval = confirmToolApproval
    }

-- | Ignore every event and deny approval questions. Used by one-turn batch
-- runs, where only the final answer is printed. Diagnostics still reach stderr,
-- because they report failures rather than presentation.
silentOutput :: Output
silentOutput =
  Output
    { outputPresent = const (pure ())
    , outputDiagnostic = consoleWriteErrorLine
    , outputSubagentCursor = id
    , outputConfirmToolCommand = \_ _ _ -> pure ToolDenied
    , outputConfirmApproval = pure ToolDenied
    }

presentInteractive :: OutputEvent -> IO ()
presentInteractive event =
  case event of
    PresentChunk text ->
      unless (null text) (consoleWrite text >> consoleFlush)
    PresentSystemPrompt context prompt ->
      consoleWriteSystemPrompt context prompt
    PresentToolDefinitions context definitions ->
      consoleWriteToolDefinitions context definitions
    PresentSubagentPrompt label prompt ->
      consoleWriteSubagentPrompt label prompt
    PresentHandlerPrompt context label showBody prompt ->
      consoleWriteHandlerPromptIn context label showBody prompt
    PresentToolCommand context name command ->
      consoleWriteToolCommandIn context name command
    PresentToolArguments context name arguments ->
      consoleWriteToolTextIn context name arguments
    PresentToolLabel context name ->
      consoleWriteToolLabelIn context name
    PresentResultLabel context name kind ->
      printOutputLabelIn context name kind
    PresentGrayLine message ->
      consoleWriteGrayLine message
    PresentCapturedOutput captured ->
      displayCapturedOutput captured
    PresentTextBlock text ->
      withGrayOutput (consoleWrite (sanitizeOutput text) >> consoleFlush)
    PresentJobList current ->
      withGrayOutput
        (mapM_ (consoleWriteLine . sanitizeOutput) (lines (jobListResult current)))
    PresentJobLog output truncation ->
      displayJobOutput output truncation

-- | Display captured command output in the order its chunks were read, as it
-- would appear if the command had inherited the terminal. Bytes are sanitized
-- and written directly, so a large result is not copied through 'String'.
displayCapturedOutput :: CapturedOutput -> IO ()
displayCapturedOutput captured = do
  stdoutInteractive <- consoleIsInteractive
  stderrInteractive <- consoleIsErrorInteractive
  let chunks = capturedChunks captured
      total = length chunks
  mapM_
    (writeChunk stdoutInteractive stderrInteractive total)
    (zip [0 ..] chunks)

writeChunk
  :: Bool
  -> Bool
  -> Int
  -> (Int, CapturedChunk)
  -> IO ()
writeChunk stdoutInteractive stderrInteractive total (index, chunk) =
  case capturedChunkStream chunk of
    Stdout -> do
      consoleWriteBytes display
      consoleFlush
    Stderr -> do
      consoleWriteErrorBytes display
      hFlush stderr
  where
    final = index + 1 == total
    interactive =
      case capturedChunkStream chunk of
        Stdout -> stdoutInteractive
        Stderr -> stderrInteractive
    bytes = sanitizeOutputBytes (capturedChunkBytes chunk)
    display =
      grayOutputBytes interactive
        (if final then trailingNewlineBytes bytes else bytes)

-- | Print a job log tail, marking a truncated window at the top.
displayJobOutput :: String -> Truncation -> IO ()
displayJobOutput output truncation = do
  interactive <- consoleIsInteractive
  consoleWrite
    (grayOutputText interactive (sanitizeOutput (jobOutputBlock output truncation)))
  consoleFlush
