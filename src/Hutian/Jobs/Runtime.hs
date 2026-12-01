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
  , newEmptyMVar
  , newMVar
  , putMVar
  , readMVar
  , takeMVar
  )
import Control.Exception
  ( IOException
  , SomeException
  , bracket
  , catch
  , finally
  , onException
  , try
  )
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as Set
import Hutian.Buffer
  ( BoundedBytes
  , appendBoundedBytes
  , newBoundedBytes
  , readBoundedBytes
  )
import Hutian.Jobs
import Hutian.Json (decodeUtf8Lenient)
import Hutian.Shell (shellProcess)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), (<.>))
import System.IO
  ( Handle
  , IOMode (..)
  , hClose
  , openFile
  )
import System.IO.Error (isDoesNotExistError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (setFileMode)
import System.Posix.IO
  ( FdOption (CloseOnExec)
  , createPipe
  , fdToHandle
  , setFdOption
  )
import System.Posix.Process (getProcessID)
import System.Posix.Signals (nullSignal, sigKILL, sigTERM, signalProcessGroup)
import System.Process
  ( CreateProcess (..)
  , ProcessHandle
  , StdStream (..)
  , createProcess_
  , getPid
  , getProcessExitCode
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
  -- | Slots reserved by a start that is still spawning its process.
  , stateStarting :: Int
  }

data RuntimeJob = RuntimeJob
  { runtimeInfo :: Job
  , runtimeHandle :: ProcessHandle
  , runtimeLog :: BoundedBytes
  , runtimeLogDone :: MVar ()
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
  state <- newMVar (JobState firstJobId Map.empty Set.empty 0)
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
-- process is started; a waiter thread records the exit status. Capacity is
-- reserved under the state lock, but the process is spawned outside it so job
-- listing and output reads are not blocked by a slow spawn.
startJob :: JobRuntime -> String -> IO (Either String Job)
startJob runtime command = do
  reserved <- modifyMVar (runtimeState runtime) $ \state ->
    if runningCount state + stateStarting state >= maxRunningJobs
      then pure (state, Left tooManyJobs)
      else
        let identifier = stateNextId state
            reservedState =
              state
                { stateNextId = nextJobId identifier
                , stateStarting = stateStarting state + 1
                }
         in pure (reservedState, Right identifier)
  case reserved of
    Left message -> pure (Left message)
    Right identifier -> do
      spawned <-
        spawnJob runtime identifier command
          `onException` releaseStarting runtime
      case spawned of
        Left message -> do
          releaseStarting runtime
          pure (Left message)
        Right runtimeJob -> do
          modifyMVar_ (runtimeState runtime) $ \state ->
            pure
              state
                { stateStarting = stateStarting state - 1
                , stateJobs =
                    Map.insert identifier runtimeJob (stateJobs state)
                }
          _ <- forkIO (waitForJob runtime runtimeJob)
          pure (Right (runtimeInfo runtimeJob))

-- | Release a reserved start slot after a failed or interrupted spawn.
releaseStarting :: JobRuntime -> IO ()
releaseStarting runtime =
  modifyMVar_ (runtimeState runtime) $ \state ->
    pure state {stateStarting = stateStarting state - 1}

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
  found <- findRuntimeJob runtime target
  case found of
    Nothing -> pure (noSuchJob target)
    Just runtimeJob -> do
      (bytes, truncated) <- readBoundedBytes (runtimeLog runtimeJob)
      let (output, lineTruncation) =
            logTailText (lineCountValue requestedLines) bytes
          truncation
            | truncated = OutputTruncated
            | otherwise = lineTruncation
      pure (Right (runtimeInfo runtimeJob, output, truncation))

-- | Keep the newest requested lines. The caller combines this line truncation
-- with the buffer's dropped flag, because the buffer may already have discarded
-- output even when the retained tail has fewer than the requested lines.
logTailText :: Int -> BS.ByteString -> (String, Truncation)
logTailText lineLimit bytes =
  (unlines selected, lineTruncation)
  where
    allLines = lines (decodeUtf8Lenient bytes)
    selected = drop (max 0 (length allLines - lineLimit)) allLines
    lineTruncation =
      if length allLines > lineLimit
        then OutputTruncated
        else OutputComplete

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
  result <-
    try (spawnWithLog runtime nextId command path)
      :: IO (Either IOException RuntimeJob)
  pure $ case result of
    Left exception -> Left ("cannot start background job: " ++ show exception)
    Right runtimeJob -> Right runtimeJob

spawnWithLog :: JobRuntime -> JobId -> String -> FilePath -> IO RuntimeJob
spawnWithLog runtime nextId command path = do
  -- Create the path up front so readers always see a log file, then let the
  -- pump own the write handle. Output is combined through one pipe so stdout
  -- and stderr keep their process order.
  logHandle <- openFile path WriteMode
  ignoreIO (setFileMode path 0o600)
  hClose logHandle
  (readFd, writeFd) <- createPipe
  setFdOption readFd CloseOnExec True
  readHandle <- fdToHandle readFd
  writeHandle <- fdToHandle writeFd
  ( do
      (_, _, _, handle) <-
        createProcess_ "hutian-job" (processSpec (runtimeWorkingDirectory runtime) writeHandle command)
      pid <- getPid handle
      ignoreIO (hClose writeHandle)
      logBuffer <- newBoundedBytes
      done <- newEmptyMVar
      _ <- forkIO (pumpJobLog handle readHandle logBuffer `finally` putMVar done ())
      pure
        RuntimeJob
          { runtimeInfo = Job nextId command (fromIntegral <$> pid) path JobRunning
          , runtimeHandle = handle
          , runtimeLog = logBuffer
          , runtimeLogDone = done
          }
    )
    `onException` do
      ignoreIO (hClose readHandle)
      ignoreIO (hClose writeHandle)

-- | A job's stdout and stderr share one pipe, and this thread retains the
-- newest bytes only. The retained tail is written to the per-job log when the
-- waiter observes the shell exit. Polling the exit code instead of waiting for
-- EOF keeps the job finished even when a background child inherited the pipe.
pumpJobLog :: ProcessHandle -> Handle -> BoundedBytes -> IO ()
pumpJobLog processHandle source buffer =
  (go `catch` \(_ :: IOException) -> pure ())
    `finally` ignoreIO (hClose source)
  where
    go = do
      chunk <- BS.hGetNonBlocking source jobLogChunkBytes
      if not (BS.null chunk)
        then do
          appendBoundedBytes maxJobLogBytes buffer chunk
          go
        else do
          exited <- isJust <$> getProcessExitCode processHandle
          if exited
            then pure ()
            else threadDelay jobLogPollMicros >> go

jobLogChunkBytes :: Int
jobLogChunkBytes = 32768

jobLogPollMicros :: Int
jobLogPollMicros = 20000

writeJobLog :: RuntimeJob -> IO ()
writeJobLog runtimeJob = do
  (bytes, _) <- readBoundedBytes (runtimeLog runtimeJob)
  BS.writeFile (jobLogPath (runtimeInfo runtimeJob)) bytes
    `catch` \(_ :: IOException) -> pure ()

-- | stdout and stderr share one output handle so the child writes to a single
-- open file description and the interleaving stays in process order.
processSpec :: FilePath -> Handle -> String -> CreateProcess
processSpec workingDirectory outputHandle command =
  (shellProcess workingDirectory command)
    { std_in = NoStream
    , std_out = UseHandle outputHandle
    , std_err = UseHandle outputHandle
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
  takeMVar (runtimeLogDone runtimeJob)
  writeJobLog runtimeJob
  let target = jobId (runtimeInfo runtimeJob)
  finished <- finishJob runtime target (jobStatusFromExit exitCode)
  forM_ finished $ \job -> do
    leftover <- case jobPid job of
      Just pid -> processGroupAlive pid
      Nothing -> pure False
    when leftover (markLeftover runtime target)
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

-- | The retained tail of one job log. The pump drops older bytes as output
-- arrives, so neither memory nor the log file grows without a bound.
maxJobLogBytes :: Int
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

ignoreIO :: IO () -> IO ()
ignoreIO action = action `catch` \(_ :: IOException) -> pure ()
