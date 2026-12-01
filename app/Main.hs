-- | Entry point for the hutian sandbox. A terminal on stdin and stdout starts
-- the interactive shell; any other invocation runs one batch turn.
module Main (main) where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar)
import Control.Exception (finally)
import Control.Monad (when)
import qualified Data.ByteString as BS
import Hutian.Agent
  ( RuntimeEnv (..)
  , discoverMcpSettings
  , runBatchInput
  , runInput
  )
import Hutian.Console
  ( configureConsole
  , consoleFlush
  , consoleWrite
  , consoleWriteErrorLine
  , resetTerminal
  )
import Hutian.Context (TurnContext (MainContext))
import Hutian.Conversation (emptyConversation)
import Hutian.Editor (InputMode (..), initialPromptBuffers)
import Hutian.History (History (..))
import Hutian.Highlight (sanitizeOutput)
import Hutian.Http.Client (newHttpClient)
import Hutian.Interrupt
  ( clearInterrupt
  , installInterruptHandler
  , newInterruptFlag
  )
import Hutian.Jobs (Job, jobFinishedLine)
import Hutian.Jobs.Runtime (withNotifyingJobRuntime)
import Hutian.Json (decodeUtf8Lenient)
import Hutian.Llm
  ( LaunchSettings (..)
  , LlmSettings (..)
  , ModelName (..)
  , loadLlmLaunch
  , systemPromptFor
  )
import Hutian.Mcp (newMcpSessionCache)
import Hutian.Output (Output (..), OutputEvent (..), interactiveOutput, silentOutput)
import Hutian.Render (trailingNewline)
import Hutian.Session
  ( Session (..)
  , SessionEffects (..)
  , runSession
  )
import Hutian.Shell (executableCommands)
import Hutian.Terminal (promptForInput)
import Hutian.Tool (toolDefinitionsText)
import Hutian.Tool.Catalog.Cache (newToolCatalogCache)
import Hutian.Transcript
  ( SessionInfo (..)
  , TranscriptEvent (..)
  )
import Hutian.Transcript.Recorder
  ( recordTranscriptMaybe
  , withTranscript
  )
import Hutian.Verbosity (Verbosity (..))
import System.Directory (getCurrentDirectory, setCurrentDirectory)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hIsTerminalDevice, stdin, stdout)

main :: IO ()
main = do
  configureConsole
  arguments <- getArgs
  parsed <- loadLlmLaunch arguments
  case parsed of
    Left message -> failLaunch message
    Right (launch, promptWords) -> do
      httpClient <- newHttpClient
      settings <- discoverMcpSettings httpClient (launchLlm launch)
      -- The launcher starts the shell in /source. Leave it before the session
      -- begins so the long-lived process does not pin that mount in gVisor;
      -- each command enters the working directory for its own lifetime.
      workingDirectory <- getCurrentDirectory
      -- Open the transcript before leaving the session directory so a relative
      -- --transcript path means the same place as the user's other paths.
      withTranscript (launchTranscript launch) $ \transcript -> do
        setCurrentDirectory "/"
        terminals <-
          (&&) <$> hIsTerminalDevice stdin <*> hIsTerminalDevice stdout
        -- An explicit prompt always means one batch turn, even on a terminal.
        let interactive = terminals && null promptWords
            sessionInfo =
              SessionInfo
                { sessionInfoModel = unModelName (settingModel settings)
                }
            finishTranscript =
              recordTranscriptMaybe transcript (TranscriptSessionEnded "exit")
        recordTranscriptMaybe transcript (TranscriptSessionStarted sessionInfo)
        interruptFlag <- newInterruptFlag
        installInterruptHandler interruptFlag
        mcpSessions <- newMcpSessionCache httpClient
        toolCatalogs <- newToolCatalogCache
        notices <- newMVar []
        let notifyJob job = do
              recordTranscriptMaybe transcript (TranscriptJobFinished job)
              modifyMVar_ notices (\pending -> pure (job : pending))
        directory <- jobDirectory
        let withEnvironment jobs = do
              let env =
                    RuntimeEnv
                      { envWorkingDirectory = workingDirectory
                      , envJobs = jobs
                      , envSettings = settings
                      , envInterrupt = interruptFlag
                      , envHttp = httpClient
                      , envMcpSessions = mcpSessions
                      , envToolCatalogs = toolCatalogs
                      , envMaxToolResultBytes = launchMaxToolResultBytes launch
                      , envShellTimeoutSeconds = launchShellTimeoutSeconds launch
                      , envRecord = recordTranscriptMaybe transcript
                      , envOutput =
                          if interactive then interactiveOutput else silentOutput
                      }
              if interactive
                then runInteractive env notices
                else runBatch env promptWords
        withNotifyingJobRuntime
          directory
          workingDirectory
          notifyJob
          withEnvironment
          `finally` finishTranscript

-- | The normal two-mode shell. Only used when stdin and stdout are terminals
-- and no prompt argument was given.
runInteractive :: RuntimeEnv -> MVar [Job] -> IO ()
runInteractive env notices = do
  let settings = envSettings env
  commands <- executableCommands
  let session =
        Session
          { sessionMode = LlmInput
          , sessionBuffers = initialPromptBuffers
          , sessionHistory = History [] []
          , sessionConversation = emptyConversation
          }
  when (settingVerbosity settings == VerbosityHigh) $ do
    let output = envOutput env
    outputPresent output (PresentSystemPrompt MainContext (systemPromptFor settings))
    outputPresent
      output
      (PresentToolDefinitions MainContext (toolDefinitionsText (settingTools settings)))
  runSession
    (sessionEffects env commands notices)
    session
    `finally` resetTerminal

-- | One model turn with no terminal presentation. The prompt comes from the
-- positional arguments, or from stdin when no arguments were given. Only the
-- main agent's final answer is written to stdout.
runBatch :: RuntimeEnv -> [String] -> IO ()
runBatch env promptWords = do
  clearInterrupt (envInterrupt env)
  message <- batchMessage promptWords
  case message of
    Left problem -> failUsage problem
    Right prompt -> do
      result <- runBatchInput env prompt
      case result of
        Left problem -> do
          consoleWriteErrorLine problem
          exitWith (ExitFailure 1)
        Right answer -> do
          consoleWrite (trailingNewline (sanitizeOutput answer))
          consoleFlush

-- | Positional arguments are the first user message. Without them, batch mode
-- reads the message from stdin; an interactive stdin would have no prompt to
-- show, so it is an error.
batchMessage :: [String] -> IO (Either String String)
batchMessage [] = do
  stdinIsTerminal <- hIsTerminalDevice stdin
  if stdinIsTerminal
    then pure (Left "hutian: pass a prompt argument or pipe one on standard input")
    else Right . decodeUtf8Lenient <$> BS.getContents
batchMessage promptWords = pure (Right (unwords promptWords))

failLaunch :: String -> IO a
failLaunch message = do
  consoleWriteErrorLine message
  exitWith (ExitFailure 2)

failUsage :: String -> IO a
failUsage message = failLaunch (message ++ "\n" ++ batchUsage)

batchUsage :: String
batchUsage =
  "usage: hutian [options] [--] [PROMPT...]\n"
    ++ "       PROMPT... | hutian [options]"

-- | The interactive loop's effects, bound to the real terminal, job runtime,
-- and model client.
sessionEffects :: RuntimeEnv -> [String] -> MVar [Job] -> SessionEffects
sessionEffects env commands notices =
  SessionEffects
    { sessionNotices = drainJobNotices (envOutput env) notices
    , sessionPrompt = promptForInput (envWorkingDirectory env) commands
    , sessionClearInterrupt = clearInterrupt (envInterrupt env)
    , sessionRunInput = runInput env
    , sessionSnapshot =
        envRecord env . TranscriptConversationSnapshot
    }

-- | Show the jobs that finished since the last prompt. Notices are queued by
-- the job waiter threads and printed only between prompts, so they never
-- interrupt a prompt or a streamed answer.
drainJobNotices :: Output -> MVar [Job] -> IO ()
drainJobNotices output notices = do
  pending <- modifyMVar notices (\jobs -> pure ([], reverse jobs))
  mapM_ (outputPresent output . PresentGrayLine . jobFinishedLine) pending

-- | Keep job logs under the session's runtime directory when one is
-- configured, matching the relay's socket convention.
jobDirectory :: IO FilePath
jobDirectory = do
  runtimeDirectory <- lookupEnv "XDG_RUNTIME_DIR"
  pure $ case runtimeDirectory of
    Just directory | not (null directory) -> directory </> "hutian-jobs"
    _ -> "/tmp/hutian-jobs"
