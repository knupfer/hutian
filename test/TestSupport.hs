-- | Shared helpers for filesystem, environment, socket, and output tests.
module TestSupport
  ( withEnv
  , temporaryFilePath
  , withTemporaryDirectory
  , withPseudoTerminalOutput
  , stdoutLlmOutput
  , testHttpClient
  , withStaticHttpServer
  , newTestMcpSessions
  , stripAnsi
  , captureStdout
  , captureStderr
  , awaitMVar
  , assertInfix
  , assertNotInfix
  , testJobId
  , testToolRuntime
  , testToolRuntimeWith
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newMVar, takeMVar, withMVar)
import Control.Exception (IOException, SomeException, catch, finally, try)
import qualified Data.ByteString as BS
import Data.Maybe (fromMaybe)
import Hutian.Context (TurnContext (MainContext))
import Hutian.Http.Client (HttpClient, newHttpClient)
import Hutian.Jobs (JobId, jobIdFromInt)
import Hutian.Jobs.Runtime (JobRuntime)
import Hutian.Json (decodeUtf8Lenient)
import Hutian.Llm (LlmOutput (..))
import Hutian.Mcp (McpSessionCache, newMcpSessionCache)
import Hutian.Output (Output)
import Hutian.Shell (defaultShellTimeoutSeconds)
import Hutian.Tool.Exec (ToolRuntime (..))
import Hutian.Tool.ResultText (defaultMaxToolResultBytes)
import Hutian.Transcript.Recorder (Transcript, recordTranscriptMaybe)
import Hutian.Verbosity (Verbosity (..))
import Network.Socket
  ( Family (AF_INET)
  , SockAddr (SockAddrInet)
  , SocketType (Stream)
  , accept
  , bind
  , close
  , defaultProtocol
  , listen
  , socket
  , socketPort
  , tupleToHostAddress
  )
import Network.Socket.ByteString (recv, sendAll)
import System.Directory
  ( createDirectory
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO (Handle, hClose, hFlush, hPutStrLn, openTempFile, stderr, stdout)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.IO
  ( FdOption (..)
  , closeFd
  , createPipe
  , dup
  , dupTo
  , fdToHandle
  , setFdOption
  , stdError
  , stdOutput
  )
import qualified System.Posix.IO.ByteString as PosixBS
import System.Posix.Terminal (openPseudoTerminal)
import System.Posix.Types (Fd)
import System.Timeout (timeout)
import Test.Tasty.HUnit (assertBool)

withEnv :: String -> String -> IO a -> IO a
withEnv name value action = do
  original <- lookupEnv name
  setEnv name value
  action `finally` maybe (unsetEnv name) (setEnv name) original

temporaryFilePath :: String -> IO FilePath
temporaryFilePath template = do
  directory <- getTemporaryDirectory
  (path, handle) <- openTempFile directory template
  hClose handle
  removeFile path
  pure path

withTemporaryDirectory :: String -> (FilePath -> IO a) -> IO a
withTemporaryDirectory template action = do
  path <- temporaryFilePath template
  createDirectory path
  action path `finally` removeDirectoryRecursive path

stripAnsi :: String -> String
stripAnsi [] = []
stripAnsi ('\ESC' : '[' : rest) = stripAnsi (dropSequence rest)
  where
    dropSequence [] = []
    dropSequence (character : characters)
      | character >= '@' && character <= '~' = characters
      | otherwise = dropSequence characters
stripAnsi (character : rest) = character : stripAnsi rest

-- | One connection pool for the test process. Tests exercise connection reuse
-- the same way a session does, without creating a manager per request.
{-# NOINLINE testHttpClient #-}
testHttpClient :: HttpClient
testHttpClient = unsafePerformIO newHttpClient

-- | A fresh MCP session cache sharing the test connection pool.
newTestMcpSessions :: IO McpSessionCache
newTestMcpSessions = newMcpSessionCache testHttpClient

-- | Serve one fixed HTTP response and call the action with its URL. The server
-- accepts one connection, reads the request headers, and closes.
withStaticHttpServer :: BS.ByteString -> (String -> IO a) -> IO a
withStaticHttpServer response action = do
  listener <- socket AF_INET Stream defaultProtocol
  bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen listener 1
  port <- (fromIntegral <$> socketPort listener :: IO Int)
  let url = "http://127.0.0.1:" ++ show port ++ "/resource"
      serve =
        ( do
            (connection, _) <- accept listener
            _ <- recv connection 4096
            sendAll connection response `finally` close connection
        )
          `catch` \(_ :: SomeException) -> pure ()
  _ <- forkIO serve
  action url `finally` close listener

-- | Stream LLM output to the test process's own stdout and stderr, so the
-- capture helpers can observe it.
stdoutLlmOutput :: LlmOutput
stdoutLlmOutput =
  LlmOutput
    { llmOutputWrite = putStr
    , llmOutputErrorLine = hPutStrLn stderr
    , llmOutputContext = MainContext
    , llmOutputVerbosity = VerbosityHigh
    , llmOutputWidth = 80
    , llmOutputRecord = const (pure ())
    , llmOutputHttp = testHttpClient
    }

-- | Captures install a process-wide redirection, so two of them must never be
-- active at once: output from one test would otherwise land in the pipe that
-- another test is reading. The reporter is deferred until all tests are done
-- (see "TestReporter"), so it cannot interleave either.
{-# NOINLINE captureLock #-}
captureLock :: MVar ()
captureLock = unsafePerformIO (newMVar ())

withCaptureLock :: IO a -> IO a
withCaptureLock action = withMVar captureLock (const action)

-- | Capture everything written to stdout while an action runs. Used by the LLM
-- streaming tests because the shell renders model output directly.
captureStdout :: IO a -> IO (a, String)
captureStdout action = withCaptureLock (captureOutput stdout stdOutput action)

-- | Capture everything written to stderr while an action runs.
captureStderr :: IO a -> IO (a, String)
captureStderr action = withCaptureLock (captureOutput stderr stdError action)

captureOutput :: Handle -> Fd -> IO a -> IO (a, String)
captureOutput handle outputFd action = do
  (readFd, writeFd) <- createPipe
  savedFd <- dup outputFd
  -- Flush before redirecting: output buffered in the handle must not land in
  -- the capture.
  hFlush handle
  _ <- dupTo writeFd outputFd
  closeFd writeFd
  result <-
    action
      `finally` do
        hFlush handle
        _ <- dupTo savedFd outputFd
        closeFd savedFd
  hFlush handle
  output <- readPipe readFd
  pure (result, output)

readPipe :: Fd -> IO String
readPipe readFd = do
  handle <- fdToHandle readFd
  contents <- BS.hGetContents handle
  hClose handle
  pure (decodeUtf8Lenient contents)

-- | Run an action with stdout and stderr attached to one pseudo-terminal, so
-- terminal-only presentation paths can be observed. The callback reads
-- everything written to the terminal while the action runs.
withPseudoTerminalOutput :: (IO String -> IO a) -> IO a
withPseudoTerminalOutput action = withCaptureLock $ do
  (master, slave) <- openPseudoTerminal
  setFdOption master NonBlockingRead True
  savedOutput <- dup stdOutput
  savedError <- dup stdError
  -- Flush before redirecting: output buffered in the handles must not land on
  -- the pseudo-terminal.
  hFlush stdout
  hFlush stderr
  _ <- dupTo slave stdOutput
  _ <- dupTo slave stdError
  closeFd slave
  action (readAvailable master)
    `finally` do
      hFlush stdout
      hFlush stderr
      _ <- dupTo savedOutput stdOutput
      _ <- dupTo savedError stdError
      closeFd savedOutput
      closeFd savedError
  where
    readAvailable master = go []
      where
        go chunks = do
          chunk <- try (PosixBS.fdRead master 4096) :: IO (Either IOException BS.ByteString)
          case chunk of
            Right bytes | not (BS.null bytes) -> go (bytes : chunks)
            _ -> pure (decodeUtf8Lenient (BS.concat (reverse chunks)))

-- | Take a value, failing the test instead of hanging if it never arrives.
awaitMVar :: String -> MVar a -> IO a
awaitMVar message variable = do
  result <- timeout 3000000 (takeMVar variable)
  maybe (ioError (userError message)) pure result

assertInfix :: BS.ByteString -> BS.ByteString -> IO ()
assertInfix needle haystack =
  assertBool
    ("expected " ++ show needle ++ " in " ++ show haystack)
    (needle `BS.isInfixOf` haystack)

assertNotInfix :: BS.ByteString -> BS.ByteString -> IO ()
assertNotInfix needle haystack =
  assertBool
    ("did not expect " ++ show needle ++ " in " ++ show haystack)
    (not (needle `BS.isInfixOf` haystack))

-- | A positive job id for tests that compare model or runtime output.
testJobId :: Int -> JobId
testJobId value = fromMaybe (error "test job id must be positive") (jobIdFromInt value)

-- | A tool runtime with silent defaults. Callers override the fields they care
-- about with a record update, so a new 'ToolRuntime' field does not break every
-- suite that builds one.
testToolRuntime
  :: FilePath
  -> JobRuntime
  -> Maybe Transcript
  -> Output
  -> IO ToolRuntime
testToolRuntime directory jobs transcript output = do
  sessions <- newTestMcpSessions
  testToolRuntimeWith sessions directory jobs transcript output

-- | A runtime that shares an existing MCP session cache, for tests that
-- discover a server before building the runtime.
testToolRuntimeWith
  :: McpSessionCache
  -> FilePath
  -> JobRuntime
  -> Maybe Transcript
  -> Output
  -> IO ToolRuntime
testToolRuntimeWith sessions directory jobs transcript output =
  pure
    ToolRuntime
      { toolRuntimeJobs = jobs
      , toolRuntimeWorkingDirectory = directory
      , toolRuntimeContext = MainContext
      , toolRuntimeVerbosity = VerbosityHigh
      , toolRuntimeMaxToolResultBytes = defaultMaxToolResultBytes
      , toolRuntimeShellTimeoutSeconds = defaultShellTimeoutSeconds
      , toolRuntimeInterrupt = Nothing
      , toolRuntimeOutput = output
      , toolRuntimeMcpSessions = sessions
      , toolRuntimeHttp = testHttpClient
      , toolRuntimeImageSupport = True
      , toolRuntimeRecord = recordTranscriptMaybe transcript
      , toolRuntimeSubagent = \_ _ _ _ -> pure (Left "not configured")
      , toolRuntimeHandler = \_ _ _ _ _ _ -> pure (Left "not configured")
      }
