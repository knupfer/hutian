{-# LANGUAGE ScopedTypeVariables #-}

{-@ LIQUID "--no-termination" @-}

-- | Shell command execution and command discovery. Display decisions are left
-- to the caller; captured output is returned as data.
module Hutian.Shell
  ( CapturedChunk (..)
  , CapturedOutput (..)
  , OutputStream (..)
  , capturedOutputText
  , capturedStderr
  , capturedStdout
  , capturedStreamsText
  , defaultShellTimeoutSeconds
  , executableCommands
  , maxCapturedStreamBytes
  , runShellCommand
  , runShellCommandCaptured
  , runShellCommandCapturedFor
  , runShellCommandStreaming
  , shellProcess
  ) where

import Control.Concurrent
  ( MVar
  , forkIO
  , modifyMVar_
  , newEmptyMVar
  , newMVar
  , putMVar
  , readMVar
  , takeMVar
  , threadDelay
  )
import Control.Exception (IOException, catch, finally, onException, try)
import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.Foldable (toList)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (nub)
import Data.Maybe (catMaybes, isJust)
import qualified Data.Sequence as Seq
import Hutian.Json (decodeUtf8Lenient)
import System.Directory
  ( doesDirectoryExist
  , emptyPermissions
  , executable
  , getPermissions
  , listDirectory
  )
import System.Exit (ExitCode (..))
import System.FilePath (getSearchPath, (</>))
import System.IO (Handle, hClose, hFlush)
import System.Posix.Signals (sigKILL, sigTERM, signalProcessGroup)
import System.Posix.Types (CPid)
import System.Process
  ( CreateProcess (..)
  , ProcessHandle
  , StdStream (CreatePipe)
  , createProcess
  , delegate_ctlc
  , getPid
  , getProcessExitCode
  , proc
  , terminateProcess
  , waitForProcess
  )
import System.Timeout (timeout)

-- | Captured output before UTF-8 decoding. Chunks stay in the order they were
-- read from the child's stdout and stderr pipes, so the model and terminal see
-- output close to the order the command wrote it. Each stream keeps at most
-- 'maxCapturedStreamBytes' of its newest output, and 'capturedTruncated' reports
-- when older bytes were dropped.
data CapturedOutput = CapturedOutput
  { capturedExitCode :: ExitCode
  , capturedChunks :: [CapturedChunk]
  , -- | Whether either stream exceeded the in-memory capture budget.
    capturedTruncated :: Bool
  }
  deriving stock (Eq, Show)

-- | One read from stdout or stderr. Chunks interleave in read order.
data CapturedChunk = CapturedChunk
  { capturedChunkStream :: OutputStream
  , capturedChunkBytes :: BS.ByteString
  }
  deriving stock (Eq, Show)

data OutputStream = Stdout | Stderr
  deriving stock (Eq, Show)

-- | The retained stdout bytes in capture order.
capturedStdout :: CapturedOutput -> BS.ByteString
capturedStdout = capturedStreamBytes Stdout

-- | The retained stderr bytes in capture order.
capturedStderr :: CapturedOutput -> BS.ByteString
capturedStderr = capturedStreamBytes Stderr

capturedStreamBytes :: OutputStream -> CapturedOutput -> BS.ByteString
capturedStreamBytes stream captured =
  BS.concat
    [ capturedChunkBytes chunk
    | chunk <- capturedChunks captured
    , capturedChunkStream chunk == stream
    ]

-- | How much of each captured stream is retained in memory. The model result
-- itself is capped much lower; this budget only keeps a useful display and
-- error tail when a command produces more output than a terminal can show.
maxCapturedStreamBytes :: Int
maxCapturedStreamBytes = 4 * 1024 * 1024

-- | The exit status reported for a command stopped by the timeout.
timeoutExitCode :: ExitCode
timeoutExitCode = ExitFailure 124

-- | Convert a positive timeout to microseconds without overflowing 'Int' even
-- for a caller that bypasses the settings parser. The cap is far beyond any
-- real command lifetime.
microsecondsForSeconds :: Int -> Int
microsecondsForSeconds seconds =
  fromInteger
    ( min
        (toInteger (maxBound :: Int))
        (toInteger seconds * 1000000)
    )

-- | The default limit for one foreground shell command.
defaultShellTimeoutSeconds :: Int
defaultShellTimeoutSeconds = 300

-- | Run a command with captured stdio, returning raw bytes. Both pipes are
-- drained concurrently so a command cannot stall on a full pipe.
runShellCommandCaptured :: FilePath -> String -> IO (Either String CapturedOutput)
runShellCommandCaptured workingDirectory line =
  fmap (fmap fst) (runShellCommandCapturedFor 0 workingDirectory line)

-- | Like 'runShellCommandCaptured', but stop after the given number of seconds
-- (zero disables the limit). The command runs in its own process group, which
-- is terminated on timeout or when the calling thread is interrupted. A
-- timeout returns the output collected so far plus 'True'.
runShellCommandCapturedFor
  :: Int
  -> FilePath
  -> String
  -> IO (Either String (CapturedOutput, Bool))
runShellCommandCapturedFor limitSeconds workingDirectory line =
  shellFailure $ do
    (maybeInput, maybeOutput, maybeError, processHandle) <-
      createProcess
        ( (shellProcess workingDirectory line)
            { std_in = CreatePipe
            , std_out = CreatePipe
            , std_err = CreatePipe
            , delegate_ctlc = False
            , create_group = True
            }
        )
    case (maybeInput, maybeOutput, maybeError) of
      (Just inputHandle, Just outputHandle, Just errorHandle) -> do
        -- The captured command gets an empty stdin, like
        -- 'readCreateProcessWithExitCode' did.
        hClose inputHandle
        pid <- getPid processHandle
        buffer <- newCaptureBuffer maxCapturedStreamBytes
        outputCapture <- newPipeCapture buffer
        errorCapture <- newPipeCapture buffer
        _ <-
          forkIO
            (readCapturedPipe processHandle outputHandle outputCapture Stdout)
        _ <-
          forkIO
            (readCapturedPipe processHandle errorHandle errorCapture Stderr)
        let cleanup = do
              mapM_ stopPipeCapture [outputCapture, errorCapture]
              terminateCaptured pid processHandle
            body = do
              exitCode <- waitForProcess processHandle
              awaitCapture outputCapture
              awaitCapture errorCapture
              capturedOutput buffer exitCode
        outcome <-
          ( if limitSeconds <= 0
              then Just <$> body
              else timeout (microsecondsForSeconds limitSeconds) body
          )
            `onException` cleanup
        case outcome of
          Just captured -> pure (Right (captured, False))
          Nothing -> do
            cleanup
            awaitCaptureSoon outputCapture
            awaitCaptureSoon errorCapture
            captured <- capturedOutput buffer timeoutExitCode
            pure (Right (captured, True))
      _ -> do
        void (waitForProcess processHandle)
        pure (Left "sh: could not capture output")

-- | Ordered capture shared by the stdout and stderr readers. The state is
-- updated under one lock so chunks retain the order they were read, and the
-- byte counters keep each stream within its own budget.
data CaptureBuffer = CaptureBuffer
  { captureBufferLimit :: Int
  , captureBufferState :: MVar CaptureState
  }

data CaptureState = CaptureState
  { captureStateChunks :: Seq.Seq CapturedChunk
  , captureStateStdoutBytes :: Int
  , captureStateStderrBytes :: Int
  , captureStateDropped :: Bool
  }

newCaptureBuffer :: Int -> IO CaptureBuffer
newCaptureBuffer limit =
  CaptureBuffer limit
    <$> newMVar (CaptureState Seq.empty 0 0 False)

-- | Incrementally collected bytes from one captured pipe. The active flag lets
-- a timeout stop appending while the reader drains the rest of the pipe.
data PipeCapture = PipeCapture
  { pipeCaptureBuffer :: CaptureBuffer
  , pipeCaptureActive :: IORef Bool
  , pipeCaptureDone :: MVar ()
  }

newPipeCapture :: CaptureBuffer -> IO PipeCapture
newPipeCapture buffer =
  PipeCapture buffer
    <$> newIORef True
    <*> newEmptyMVar

stopPipeCapture :: PipeCapture -> IO ()
stopPipeCapture capture = writeIORef (pipeCaptureActive capture) False

awaitCapture :: PipeCapture -> IO ()
awaitCapture = takeMVar . pipeCaptureDone

awaitCaptureSoon :: PipeCapture -> IO ()
awaitCaptureSoon capture =
  ignoreIOException (timeout captureDrainMicros (awaitCapture capture))

capturedOutput :: CaptureBuffer -> ExitCode -> IO CapturedOutput
capturedOutput buffer exitCode = do
  state <- readMVar (captureBufferState buffer)
  pure
    CapturedOutput
      { capturedExitCode = exitCode
      , capturedChunks = toList (captureStateChunks state)
      , capturedTruncated = captureStateDropped state
      }

appendCaptured :: PipeCapture -> OutputStream -> BS.ByteString -> IO ()
appendCaptured pipe stream bytes =
  modifyMVar_ (captureBufferState buffer) $ \state ->
    pure
      ( appendCaptureChunk
          (captureBufferLimit buffer)
          stream
          bytes
          state
      )
  where
    buffer = pipeCaptureBuffer pipe

appendCaptureChunk
  :: Int
  -> OutputStream
  -> BS.ByteString
  -> CaptureState
  -> CaptureState
appendCaptureChunk limit stream bytes state =
  trimStream limit stream appended
  where
    oversized = BS.length bytes > limit
    retained =
      if oversized
        then BS.drop (BS.length bytes - limit) bytes
        else bytes
    appended =
      (bumpStream stream (BS.length retained) state)
        { captureStateChunks =
            captureStateChunks state Seq.|> CapturedChunk stream retained
        , captureStateDropped = captureStateDropped state || oversized
        }

bumpStream :: OutputStream -> Int -> CaptureState -> CaptureState
bumpStream Stdout amount state =
  state {captureStateStdoutBytes = captureStateStdoutBytes state + amount}
bumpStream Stderr amount state =
  state {captureStateStderrBytes = captureStateStderrBytes state + amount}

trimStream :: Int -> OutputStream -> CaptureState -> CaptureState
trimStream limit stream state
  | excess <= 0 = state
  | otherwise =
      let (chunks, dropped) =
            dropStreamBytes stream excess (captureStateChunks state)
       in (setStreamBytes stream (streamBytes stream state - dropped) state)
            { captureStateChunks = chunks
            , captureStateDropped = True
            }
  where
    excess = streamBytes stream state - limit

streamBytes :: OutputStream -> CaptureState -> Int
streamBytes Stdout = captureStateStdoutBytes
streamBytes Stderr = captureStateStderrBytes

setStreamBytes :: OutputStream -> Int -> CaptureState -> CaptureState
setStreamBytes Stdout amount state =
  state {captureStateStdoutBytes = amount}
setStreamBytes Stderr amount state =
  state {captureStateStderrBytes = amount}

-- | Drop exactly the requested number of bytes of one stream from its oldest
-- chunks, leaving the other stream and the global order untouched.
dropStreamBytes
  :: OutputStream
  -> Int
  -> Seq.Seq CapturedChunk
  -> (Seq.Seq CapturedChunk, Int)
dropStreamBytes stream excess = go excess Seq.empty
  where
    go remaining result queue
      | remaining <= 0 = (result Seq.>< queue, excess)
      | otherwise =
          case Seq.viewl queue of
            Seq.EmptyL -> (result, excess - remaining)
            chunk Seq.:< rest
              | capturedChunkStream chunk /= stream ->
                  go remaining (result Seq.|> chunk) rest
              | chunkLength <= remaining ->
                  go (remaining - chunkLength) result rest
              | otherwise ->
                  let kept = BS.drop remaining (capturedChunkBytes chunk)
                   in go
                        0
                        (result Seq.|> chunk {capturedChunkBytes = kept})
                        rest
              where
                chunkLength = BS.length (capturedChunkBytes chunk)

-- | Read one captured pipe until the child exits and no more output is
-- waiting. EOF is not enough: a background child can inherit the pipe and keep
-- it open. The non-blocking poll and the active flag make both timeout and
-- interrupt stop promptly. Polling starts fast so a short command returns
-- immediately, then backs off for a long-running silent process.
readCapturedPipe
  :: ProcessHandle
  -> Handle
  -> PipeCapture
  -> OutputStream
  -> IO ()
readCapturedPipe processHandle source capture stream =
  (go captureFastPullMicros `catch` \(_ :: IOException) -> pure ())
    `finally` do
      ignoreIOException (hClose source)
      putMVar (pipeCaptureDone capture) ()
  where
    go delay = do
      active <- readIORef (pipeCaptureActive capture)
      if not active
        then pure ()
        else do
          chunk <- BS.hGetNonBlocking source captureChunkBytes
          if not (BS.null chunk)
            then do
              appendCaptured capture stream chunk
              go captureFastPullMicros
            else do
              exited <- isJust <$> getProcessExitCode processHandle
              if exited
                then pure ()
                else do
                  threadDelay delay
                  go (min capturePollMicros (delay * 2))

captureChunkBytes :: Int
captureChunkBytes = 4096

captureFastPullMicros :: Int
captureFastPullMicros = 1000

capturePollMicros :: Int
capturePollMicros = 20000

captureDrainMicros :: Int
captureDrainMicros = 200000

-- | How long SIGTERM gets before SIGKILL when a captured command is stopped.
terminateGraceMicros :: Int
terminateGraceMicros = 200000

-- | Stop a captured command and its process group. The short pause lets a
-- well-behaved shell exit on SIGTERM before SIGKILL.
terminateCaptured :: Maybe CPid -> ProcessHandle -> IO ()
terminateCaptured pid processHandle = do
  case pid of
    Just value -> do
      ignoreIOException (signalProcessGroup sigTERM value)
      threadDelay terminateGraceMicros
      ignoreIOException (signalProcessGroup sigKILL value)
    Nothing -> ignoreIOException (terminateProcess processHandle)
  ignoreIOException (timeout captureDrainMicros (waitForProcess processHandle))

ignoreIOException :: forall a. IO a -> IO ()
ignoreIOException action =
  void (try action :: IO (Either IOException a))

-- | The text sent to the model for a captured command. The bytes are decoded
-- once, and a successful command avoids copying the payload to append an empty
-- suffix.
capturedOutputText :: CapturedOutput -> String
capturedOutputText captured =
  capturedStreamsText captured ++ shellExitSuffix (capturedExitCode captured)

-- | The decoded stdout and stderr in the order their chunks were read, without
-- an exit suffix. If the capture budget dropped earlier bytes, the text says so
-- before the retained output.
capturedStreamsText :: CapturedOutput -> String
capturedStreamsText captured =
  decodeUtf8Lenient outputBytes ++ captureTruncationNote captured
  where
    outputBytes = BS.concat (map capturedChunkBytes (capturedChunks captured))

captureTruncationNote :: CapturedOutput -> String
captureTruncationNote captured
  | capturedTruncated captured =
      "\n[output capture truncated: showing only the retained output]\n"
  | otherwise = ""

-- | Run a command with inherited stdio. Returns an error message only when the
-- process could not be started.
runShellCommand :: FilePath -> String -> IO (Either String ())
runShellCommand workingDirectory line =
  shellFailure $ do
    (_, _, _, processHandle) <-
      createProcess
        (shellProcess workingDirectory line)
          { delegate_ctlc = False
          }
    void (waitForProcess processHandle)
    pure (Right ())

-- | Run a command with captured stdio and stream each chunk through the given
-- byte transform to the supplied handles. Callers use this when output is not
-- a terminal: escape sequences can then be neutralized without giving up
-- streaming.
runShellCommandStreaming
  :: (BS.ByteString -> BS.ByteString)
  -> Handle
  -> Handle
  -> FilePath
  -> String
  -> IO (Either String ())
runShellCommandStreaming transformBytes outputDestination errorDestination workingDirectory line =
  shellFailure $ do
    (_, maybeOutput, maybeError, processHandle) <-
      createProcess
        ( (shellProcess workingDirectory line)
            { std_out = CreatePipe
            , std_err = CreatePipe
            , delegate_ctlc = False
            }
        )
    case (maybeOutput, maybeError) of
      (Just outputHandle, Just errorHandle) -> do
        outputDone <- newEmptyMVar
        errorDone <- newEmptyMVar
        _ <-
          forkIO $
            copyPipe processHandle transformBytes outputHandle outputDestination
              `finally` putMVar outputDone ()
        _ <-
          forkIO $
            copyPipe processHandle transformBytes errorHandle errorDestination
              `finally` putMVar errorDone ()
        _ <- waitForProcess processHandle
        takeMVar outputDone
        takeMVar errorDone
        pure (Right ())
      _ -> do
        _ <- waitForProcess processHandle
        pure (Left "sh: could not capture output")

-- | Drain one pipe until the child has exited and no more output is waiting.
-- End-of-file alone is not enough: a background process can inherit the pipe
-- and keep it open long after the command itself returns.
copyPipe
  :: ProcessHandle
  -> (BS.ByteString -> BS.ByteString)
  -> Handle
  -> Handle
  -> IO ()
copyPipe processHandle transformBytes source destination =
  go `catch` \(_ :: IOException) -> pure ()
  where
    go = do
      chunk <- BS.hGetNonBlocking source copyChunkBytes
      if not (BS.null chunk)
        then do
          BS.hPut destination (transformBytes chunk)
          hFlush destination
          go
        else do
          exited <- isJust <$> getProcessExitCode processHandle
          if exited
            then hClose source
            else threadDelay copyPollMicros >> go

copyChunkBytes :: Int
copyChunkBytes = 4096

-- | How often a pipe with no data checks whether the child has exited.
copyPollMicros :: Int
copyPollMicros = 20000

-- | Run a shell action, turning a synchronous IO failure into a message for
-- the model. Every shell entry point reports failures the same way.
shellFailure :: IO (Either String a) -> IO (Either String a)
shellFailure action =
  action `catch` \(err :: IOException) -> pure (Left ("sh: " ++ show err))

-- | Commands start in the session directory, but the long-lived shell must not
-- keep its own working directory there. gVisor caches the directory listing of
-- a mount while a process is inside it, even with the dentry cache disabled, so
-- a shell that stayed in @/source@ would hide files created on the host after
-- startup. Each command gets its own fresh lookup instead.
shellProcess :: FilePath -> String -> CreateProcess
shellProcess workingDirectory line =
  (proc "/bin/sh" ["-c", line]) { cwd = Just workingDirectory }

-- | The trailing text that reports a non-zero command exit status.
shellExitSuffix :: ExitCode -> String
shellExitSuffix ExitSuccess = ""
shellExitSuffix (ExitFailure code) = "\n[exit " ++ show code ++ "]\n"

executableCommands :: IO [String]
executableCommands = nub . concat <$> (getSearchPath >>= mapM commandsIn)
  where
    commandsIn dir = do
      entries <- listDirectory dir `catch` \(_ :: IOException) -> pure []
      catMaybes <$> mapM (executableIn dir) entries

    executableIn dir entry = do
      let candidate = dir </> entry
      isDirectory <- doesDirectoryExist candidate `catch` \(_ :: IOException) -> pure True
      permissions <- getPermissions candidate `catch` \(_ :: IOException) -> pure emptyPermissions
      pure $
        if not isDirectory && executable permissions
          then Just entry
          else Nothing
