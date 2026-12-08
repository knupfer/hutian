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
  , consoleSupportsColor
  , consoleWidth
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
import Hutian.Image
  ( ImageAttachment
  , loadImageAttachmentNamed
  , maxImagesPerPrompt
  )
import Hutian.Interrupt
  ( clearInterrupt
  , installInterruptHandler
  , newInterruptFlag
  )
import Hutian.Jobs (Job, jobFinishedLine)
import Hutian.Jobs.Runtime (withNotifyingJobRuntime)
import Hutian.Json (decodeUtf8Lenient)
import Hutian.Markdown (renderMarkdownComplete)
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
import System.FilePath (isAbsolute, (</>))
import System.IO (hIsTerminalDevice, stdin, stdout)

main :: IO ()
main = do
  configureConsole
  arguments <- getArgs
  parsed <- loadLlmLaunch arguments
  case parsed of
    Left message -> failLaunch message
    Right (launch, promptWords) -> do
      terminals <- (&&) <$> hIsTerminalDevice stdin <*> hIsTerminalDevice stdout
      -- Images are supplied for one batch prompt. The interactive shell has no
      -- attachment command, so fail early instead of silently ignoring them.
      when (terminals && null promptWords && not (null (launchImagePaths launch))) $
        failUsage "hutian: --image requires a prompt argument"
      httpClient <- newHttpClient
      mcpSessions <- newMcpSessionCache httpClient
      settings <- discoverMcpSettings mcpSessions (launchLlm launch)
      -- The launcher starts the shell in /source. Leave it before the session
      -- begins so the long-lived process does not pin that mount in gVisor;
      -- each command enters the working directory for its own lifetime.
      workingDirectory <- getCurrentDirectory
      -- Open the transcript before leaving the session directory so a relative
      -- --transcript path means the same place as the user's other paths.
      withTranscript (launchTranscript launch) $ \transcript -> do
        setCurrentDirectory "/"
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
                else runBatch env promptWords (launchImagePaths launch)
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
runBatch :: RuntimeEnv -> [String] -> [FilePath] -> IO ()
runBatch env promptWords imagePaths = do
  clearInterrupt (envInterrupt env)
  message <- batchMessage promptWords
  case message of
    Left problem -> failUsage problem
    Right prompt -> do
      images <- loadImages (envWorkingDirectory env) imagePaths
      case images of
        Left problem -> failUsage problem
        Right attachments -> do
          result <- runBatchInput env prompt attachments
          case result of
            Left problem -> do
              consoleWriteErrorLine problem
              exitWith (ExitFailure 1)
            Right answer -> do
              styled <- consoleSupportsColor
              let plain = sanitizeOutput answer
              output <-
                if styled
                  then do
                    width <- consoleWidth
                    pure (renderMarkdownComplete width plain)
                  else pure plain
              consoleWrite (trailingNewline output)
              consoleFlush

-- | Read every @--image@ path. The count is bounded so one prompt cannot send
-- an unbounded number of attachments.
loadImages :: FilePath -> [FilePath] -> IO (Either String [ImageAttachment])
loadImages workingDirectory paths
  | length paths > maxImagesPerPrompt =
      pure
        ( Left
            ( "hutian: at most "
                ++ show maxImagesPerPrompt
                ++ " images may be attached to one prompt"
            )
        )
  | otherwise = go [] paths
  where
    go collected [] = pure (Right (reverse collected))
    go collected (path : rest) = do
      -- The process moves to / before the batch turn so the sandbox working
      -- directory is not pinned. Resolve relative image paths against the
      -- project directory that was captured at startup.
      let resolved
            | isAbsolute path = path
            | otherwise = workingDirectory </> path
      result <- loadImageAttachmentNamed path resolved
      case result of
        Left message -> pure (Left ("hutian: " ++ message))
        Right image -> go (image : collected) rest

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
