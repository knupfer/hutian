{-# LANGUAGE ScopedTypeVariables #-}

-- | Runtime for background jobs: starts commands with their output redirected
-- to per-job logs, tracks exits, and stops process groups. Pure job data and
-- text live in "Hutian.Jobs".
module Hutian.Jobs.Runtime
  ( JobRuntime
  , jobSessionDirectory
  , withJobRuntime
  , withNotifyingJobRuntime
  , startJob
  , listJobs
  , readJobOutput
  , killJob
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
  ( MVar
  , modifyMVar
  , modifyMVar_
  , newMVar
  , readMVar
  )
import qualified Data.Set as Set
import Control.Exception
  ( IOException
  , SomeException
  , bracket
  , catch
  , displayException
  , onException
  , try
  )
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import Hutian.Jobs
import Hutian.Json (decodeUtf8Lenient)
import Hutian.Shell (shellProcess)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), (<.>))
import System.IO
  ( Handle
  , IOMode (..)
  , SeekMode (..)
  , hClose
  , hFileSize
  , hSeek
  , openFile
  , withBinaryFile
  )
import System.IO.Error (isDoesNotExistError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)
import System.Posix.Signals (nullSignal, sigKILL, sigTERM, signalProcessGroup)
import System.Process
  ( CreateProcess (..)
  , ProcessHandle
  , StdStream (..)
  , createProcess_
  , getPid
  , terminateProcess
  , waitForProcess
  )

-- | The live job table for one shell session. Jobs are keyed by id, which is
-- also start order, so listing, lookup, and status updates all stay total.
data JobRuntime = JobRuntime
  { runtimeDirectory :: FilePath
  , runtimeWorkingDirectory :: FilePath
  , runtimeState :: MVar JobState
  -- | Called once when a job's shell exits, from the waiter thread.
  , runtimeNotify :: Job -> IO ()
  }

data JobState = JobState
  { stateNextId :: JobId
  , stateJobs :: Map.Map JobId RuntimeJob
  -- | Jobs whose shell exited but whose process group was still alive.
  , stateLeftovers :: Set.Set JobId
  }

data RuntimeJob = RuntimeJob
  { runtimeInfo :: Job
  , runtimeHandle :: ProcessHandle
  }

-- | The private per-session directory that holds job logs and tool-result
-- recordings. Product code uses it for scratch files that must stay inside the
-- sandbox but out of the user's working directory.
jobSessionDirectory :: JobRuntime -> FilePath
jobSessionDirectory = runtimeDirectory

-- | Create a job runtime for one shell session and stop every remaining job
-- when the action finishes. Like the sandbox itself, jobs do not survive the
-- shell that owns them. Jobs run in the given working directory without making
-- the long-lived shell enter it.
withJobRuntime :: FilePath -> FilePath -> (JobRuntime -> IO a) -> IO a
withJobRuntime directory workingDirectory =
  withNotifyingJobRuntime directory workingDirectory (\_ -> pure ())

-- | 'withJobRuntime' plus a callback for every job whose shell exits. The
-- callback runs on the waiter thread, so it must be safe to call concurrently
-- with a turn.
withNotifyingJobRuntime
  :: FilePath
  -> FilePath
  -> (Job -> IO ())
  -> (JobRuntime -> IO a)
  -> IO a
withNotifyingJobRuntime directory workingDirectory notify =
  bracket (newJobRuntime directory workingDirectory notify) shutdownJobs

newJobRuntime :: FilePath -> FilePath -> (Job -> IO ()) -> IO JobRuntime
newJobRuntime root workingDirectory notify = do
  directory <- createSessionDirectory root
  state <- newMVar (JobState firstJobId Map.empty Set.empty)
  pure (JobRuntime directory workingDirectory state notify)

-- | Every runtime gets its own log directory, so ids that start again at 1
-- cannot overwrite or append to a previous session's logs.
createSessionDirectory :: FilePath -> IO FilePath
createSessionDirectory root = do
  prepareJobDirectory root
  pid <- getProcessID
  number <-
    atomicModifyIORef' runtimeCounter (\count -> (count + 1, count + 1))
  let directory =
        root </> ("session-" ++ show pid ++ "-" ++ show number)
  createDirectoryIfMissing True directory
  ignoreIO (setFileMode directory 0o700)
  pure directory

{-# NOINLINE runtimeCounter #-}
runtimeCounter :: IORef Int
runtimeCounter = unsafePerformIO (newIORef 0)

-- | Start a command in the background. The command runs in a new process group
-- with stdin closed and stdout/stderr written to a log. Returns as soon as the
-- process is started; a waiter thread records the exit status.
startJob :: JobRuntime -> String -> IO (Either String Job)
startJob runtime command = do
  result <- modifyMVar (runtimeState runtime) $ \state ->
    if runningCount state >= maxRunningJobs
      then pure (state, Left tooManyJobs)
      else do
        spawned <- spawnJob runtime (stateNextId state) command
        pure $ case spawned of
          Left message -> (state, Left message)
          Right runtimeJob ->
            let info = runtimeInfo runtimeJob
                state' =
                  state
                    { stateNextId = nextJobId (stateNextId state)
                    , stateJobs = Map.insert (jobId info) runtimeJob (stateJobs state)
                    }
             in (state', Right runtimeJob)
  case result of
    Left message -> pure (Left message)
    Right runtimeJob -> do
      _ <- forkIO (waitForJob runtime runtimeJob)
      pure (Right (runtimeInfo runtimeJob))

-- | Jobs are listed in start order. Finished jobs stay available for output
-- and status reporting until the shell exits.
listJobs :: JobRuntime -> IO [Job]
listJobs runtime = map runtimeInfo <$> listRuntimeJobs runtime

listRuntimeJobs :: JobRuntime -> IO [RuntimeJob]
listRuntimeJobs runtime = Map.elems . stateJobs <$> readMVar (runtimeState runtime)

-- | Read a bounded tail of a job's log. A requested wait lets the caller give a
-- running job a moment to finish before reading. The job and whether the output
-- was truncated are returned so both the terminal and the model can describe it.
readJobOutput
  :: JobRuntime
  -> JobId
  -> LineCount
  -> WaitSeconds
  -> IO (Either String (Job, String, Truncation))
readJobOutput runtime target requestedLines requestedWait = do
  waitForJobFinish runtime target requestedWait
  found <- findJob runtime target
  case found of
    Nothing -> pure (noSuchJob target)
    Just job -> do
      tailResult <- readLogTail (jobLogPath job) (lineCountValue requestedLines)
      pure $ case tailResult of
        Left message -> Left message
        Right (output, truncation) -> Right (job, output, truncation)

-- | Poll until the job's shell exits or the wait runs out.
waitForJobFinish :: JobRuntime -> JobId -> WaitSeconds -> IO ()
waitForJobFinish runtime target requestedWait =
  wait (waitSecondsValue requestedWait * 10)
  where
    wait 0 = pure ()
    wait remaining = do
      found <- findJob runtime target
      case found of
        Just job | jobStatus job == JobRunning -> do
          threadDelay 100000
          wait (remaining - 1)
        _ -> pure ()

-- | Ask a job to stop, then force it if it does not exit. A job whose shell
-- already exited can still leave children in its process group; those are
-- stopped too. The final job and what was still alive are returned.
killJob :: JobRuntime -> JobId -> IO (Either String (Job, JobActivity))
killJob runtime target = do
  found <- findRuntimeJob runtime target
  case found of
    Nothing -> pure (noSuchJob target)
    Just runtimeJob -> do
      let job = runtimeInfo runtimeJob
      groupAlive <- case jobPid job of
        Just pid -> processGroupAlive pid
        Nothing -> pure False
      case jobStatus job of
        JobRunning -> do
          stopJob runtime runtimeJob
          clearLeftover runtime target
          current <- findJob runtime target
          pure (Right (fromMaybe job current, JobWasRunning))
        _
          | groupAlive -> do
              stopGroup (jobPid job)
              stillAlive <- case jobPid job of
                Just pid -> processGroupAlive pid
                Nothing -> pure False
              unless stillAlive (clearLeftover runtime target)
              current <- findJob runtime target
              pure
                ( Right
                    ( fromMaybe job current
                    , if stillAlive then JobGroupSurvived else JobGroupStopped
                    )
                )
          | otherwise -> pure (Right (job, JobAlreadyFinished))

maxRunningJobs :: Int
maxRunningJobs = 8

tooManyJobs :: String
tooManyJobs = "too many background jobs are already running; stop one first"

runningCount :: JobState -> Int
runningCount state = length (filter isRunning (Map.elems (stateJobs state)))

isRunning :: RuntimeJob -> Bool
isRunning runtimeJob = jobStatus (runtimeInfo runtimeJob) == JobRunning

-- | Create the log root and mark it private to the sandbox user. Each runtime
-- creates its own private subdirectory under it.
prepareJobDirectory :: FilePath -> IO ()
prepareJobDirectory directory = do
  createDirectoryIfMissing True directory
  ignoreIO (setFileMode directory 0o700)

spawnJob :: JobRuntime -> JobId -> String -> IO (Either String RuntimeJob)
spawnJob runtime nextId command = do
  let path = logPath runtime nextId
  logHandle <- openFile path WriteMode
  ignoreIO (setFileMode path 0o600)
  let closeHandle = ignoreIO (hClose logHandle)
  ( do
      (_, _, _, handle) <-
        createProcess_ "hutian-job" (processSpec (runtimeWorkingDirectory runtime) logHandle command)
      pid <- getPid handle
      ignoreIO (hClose logHandle)
      pure . Right $
        RuntimeJob
          (Job nextId command (fromIntegral <$> pid) path JobRunning)
          handle
    )
    `onException` closeHandle
    `catch` \(exception :: IOException) ->
      pure (Left ("cannot start background job: " ++ show exception))

-- | stdout and stderr share one open handle so the child writes to a single
-- open file description and the interleaving stays in process order.
processSpec :: FilePath -> Handle -> String -> CreateProcess
processSpec workingDirectory logHandle command =
  (shellProcess workingDirectory command)
    { std_in = NoStream
    , std_out = UseHandle logHandle
    , std_err = UseHandle logHandle
    , create_group = True
    -- Closing inherited descriptors walks every descriptor up to
    -- RLIMIT_NOFILE in the child. The limit is large inside the sandbox, so the
    -- loop delays the start notice by seconds. Foreground commands leave the
    -- default of not closing descriptors as well; stdin is closed and stdio is
    -- redirected here, and the sandbox already bounds what a job can reach.
    , close_fds = False
    }

logPath :: JobRuntime -> JobId -> FilePath
logPath runtime nextId = runtimeDirectory runtime </> jobIdText nextId <.> "log"

waitForJob :: JobRuntime -> RuntimeJob -> IO ()
waitForJob runtime runtimeJob = do
  exitCode <- waitForProcess (runtimeHandle runtimeJob)
  let target = jobId (runtimeInfo runtimeJob)
  finished <- finishJob runtime target (jobStatusFromExit exitCode)
  forM_ finished $ \job -> do
    leftover <- case jobPid job of
      Just pid -> processGroupAlive pid
      Nothing -> pure False
    if leftover
      then markLeftover runtime target
      else trimJobLog (jobLogPath job)
    runtimeNotify runtime job
      `catch` \(_ :: SomeException) -> pure ()

-- | Record the exit once. Returns the finished job only for the transition out
-- of 'JobRunning', so the waiter notifies exactly once.
finishJob :: JobRuntime -> JobId -> JobStatus -> IO (Maybe Job)
finishJob runtime target status =
  modifyMVar (runtimeState runtime) $ \state ->
    case Map.lookup target (stateJobs state) of
      Just runtimeJob
        | jobStatus (runtimeInfo runtimeJob) == JobRunning ->
            let info = (runtimeInfo runtimeJob) {jobStatus = status}
                finished = runtimeJob {runtimeInfo = info}
                state' =
                  state
                    { stateJobs = Map.insert target finished (stateJobs state)
                    }
             in pure (state', Just info)
      _ -> pure (state, Nothing)

-- | Remember a job whose shell exited while its process group still had
-- members, so shutdown can signal that group without touching finished groups.
markLeftover :: JobRuntime -> JobId -> IO ()
markLeftover runtime target =
  modifyMVar_ (runtimeState runtime) $ \state ->
    pure state {stateLeftovers = Set.insert target (stateLeftovers state)}

clearLeftover :: JobRuntime -> JobId -> IO ()
clearLeftover runtime target =
  modifyMVar_ (runtimeState runtime) $ \state ->
    pure state {stateLeftovers = Set.delete target (stateLeftovers state)}

-- | Keep at most the last 'maxJobLogBytes' bytes of a finished log. The model
-- already reads only a tail, so dropping the head loses nothing it can see.
trimJobLog :: FilePath -> IO ()
trimJobLog path = do
  kept <-
    try
      ( withBinaryFile path ReadMode $ \handle -> do
          size <- hFileSize handle
          if size <= maxJobLogBytes
            then pure Nothing
            else do
              hSeek handle AbsoluteSeek (size - maxJobLogBytes)
              bytes <- BS.hGet handle (fromIntegral maxJobLogBytes)
              pure (Just (dropPartialLine bytes))
      )
      :: IO (Either IOException (Maybe BS.ByteString))
  case kept of
    Right (Just bytes) ->
      BS.writeFile path bytes
        `catch` \(_ :: IOException) -> pure ()
    _ -> pure ()
  where
    dropPartialLine bytes =
      case BS.elemIndex 10 bytes of
        Just index -> BS.drop (index + 1) bytes
        -- No newline to align on: keep the window rather than emptying the log.
        Nothing -> bytes

maxJobLogBytes :: Integer
maxJobLogBytes = 1024 * 1024

findJob :: JobRuntime -> JobId -> IO (Maybe Job)
findJob runtime target = fmap runtimeInfo <$> findRuntimeJob runtime target

noSuchJob :: JobId -> Either String a
noSuchJob target = Left ("no such job: " ++ jobIdText target)

findRuntimeJob :: JobRuntime -> JobId -> IO (Maybe RuntimeJob)
findRuntimeJob runtime target =
  Map.lookup target . stateJobs <$> readMVar (runtimeState runtime)

-- | Stop a job's shell and its process group, escalating to SIGKILL when the
-- group outlives SIGTERM.
stopJob :: JobRuntime -> RuntimeJob -> IO ()
stopJob runtime runtimeJob = do
  stopGroup (jobPid (runtimeInfo runtimeJob))
  case jobPid (runtimeInfo runtimeJob) of
    Just _ -> waitForExit runtime (jobId (runtimeInfo runtimeJob)) 50
    Nothing -> ignoreIO (terminateProcess (runtimeHandle runtimeJob))

stopGroup :: Maybe Int -> IO ()
stopGroup Nothing = pure ()
stopGroup (Just pid) = do
  ignoreIO (signalProcessGroup sigTERM (fromIntegral pid))
  waitForGroupExit pid 50
  alive <- processGroupAlive pid
  when alive $ do
    ignoreIO (signalProcessGroup sigKILL (fromIntegral pid))
    waitForGroupExit pid 50

-- | Whether any process remains in the group. The null signal does not deliver
-- anything; a permission error still means the group exists.
processGroupAlive :: Int -> IO Bool
processGroupAlive pid = do
  result <-
    try (signalProcessGroup nullSignal (fromIntegral pid))
      :: IO (Either IOException ())
  pure $ case result of
    Right () -> True
    Left exception -> not (isDoesNotExistError exception)

waitForGroupExit :: Int -> Int -> IO ()
waitForGroupExit _ 0 = pure ()
waitForGroupExit pid attempts = do
  alive <- processGroupAlive pid
  when alive (threadDelay 20000 >> waitForGroupExit pid (attempts - 1))

waitForExit :: JobRuntime -> JobId -> Int -> IO ()
waitForExit _ _ 0 = pure ()
waitForExit runtime target attempts = do
  found <- findJob runtime target
  case found of
    Just job | jobStatus job == JobRunning ->
      threadDelay 20000 >> waitForExit runtime target (attempts - 1)
    _ -> pure ()

-- | Stop every recorded process group, including the leftovers of a job whose
-- shell already exited. Signalling a group that is already gone is ignored.
-- | Stop every running job and any process group left behind by an exited
-- shell. Groups of jobs that finished cleanly are never signalled, so a reused
-- pid cannot be mistaken for one of them.
shutdownJobs :: JobRuntime -> IO ()
shutdownJobs runtime = do
  state <- readMVar (runtimeState runtime)
  let jobs = Map.elems (stateJobs state)
      leftovers = stateLeftovers state
      pids =
        [ pid
        | job <- jobs
        , isRunning job || Set.member (jobId (runtimeInfo job)) leftovers
        , Just pid <- [jobPid (runtimeInfo job)]
        ]
      handles =
        [ runtimeHandle job
        | job <- jobs
        , isNothing (jobPid (runtimeInfo job))
        , isRunning job
        ]
  unless (null pids && null handles) $ do
    forM_ handles (ignoreIO . terminateProcess)
    forM_ pids $ \pid -> do
      alive <- processGroupAlive pid
      when alive (ignoreIO (signalProcessGroup sigTERM (fromIntegral pid)))
    threadDelay 200000
    forM_ pids $ \pid -> do
      alive <- processGroupAlive pid
      when alive $ do
        ignoreIO (signalProcessGroup sigKILL (fromIntegral pid))
        waitForGroupExit pid 50

-- | Read at most @lineLimit@ lines from the end of a file. At most 64 KiB is
-- read, so a chatty job cannot make reading its output unbounded. A log that
-- cannot be read is reported instead of looking empty.
readLogTail :: FilePath -> Int -> IO (Either String (String, Truncation))
readLogTail path lineLimit = do
  result <-
    try (withBinaryFile path ReadMode (readTail (max 1 lineLimit)))
      :: IO (Either IOException (String, Truncation))
  pure $ case result of
    Left exception -> Left ("cannot read job log: " ++ displayException exception)
    Right value -> Right value
  where
    readTail limit handle = do
      size <- hFileSize handle
      let window = 65536 :: Integer
          start = max 0 (size - window)
      hSeek handle AbsoluteSeek start
      bytes <- BS.hGet handle (fromIntegral (size - start))
      let text = decodeUtf8Lenient bytes
          withoutPartial = if start > 0 then dropFirstLine text else text
          allLines = lines withoutPartial
          selected = drop (max 0 (length allLines - limit)) allLines
          truncation =
            if start > 0 || length allLines > limit
              then OutputTruncated
              else OutputComplete
      pure (unlines selected, truncation)

    dropFirstLine value =
      case break (== '\n') value of
        (_, []) -> ""
        (_, _ : rest) -> rest

ignoreIO :: IO () -> IO ()
ignoreIO action = action `catch` \(_ :: IOException) -> pure ()
