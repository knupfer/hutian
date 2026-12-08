{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Streaming HTTP client for llama.cpp. Settings, request bodies, and the
-- stream reducer are pure and live in their own modules; this module only
-- performs network and terminal IO.
module Hutian.Llm
  ( module Hutian.Llm.Request
  , module Hutian.Llm.Settings
  , module Hutian.Llm.Stream
  , LlmOutput (..)
  , loadLlmLaunch
  , runLlmWithTools
  , runLlmWithToolsWithImages
  , runLlmContinuation
  ) where

import Control.Exception
  ( SomeException
  , displayException
  , evaluate
  , try
  )
import Control.Monad (unless)
import Data.Aeson (Value)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isSpace)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import Hutian.Conversation (Conversation)
import Hutian.Http.Body (readBodyAtMost)
import Hutian.Http.Client (HttpClient, httpManager)
import Hutian.Image (ImageAttachment)
import Hutian.Interrupt (InterruptFlag, isInterrupted, raceInterruptWith)
import Hutian.Llm.Presentation
  ( StreamPresenter
  , finishPresentation
  , initialStreamPresenterInWidth
  , presentStreamEvent
  )
import Hutian.Llm.Request
import Hutian.Llm.Settings
import Hutian.Llm.Stream
import Hutian.Llm.UnixSocket (postUnixStream)
import Hutian.Render (TurnContext)
import Hutian.Transcript (TranscriptEvent (..))
import Hutian.Verbosity (Verbosity)
import Network.HTTP.Client
import Network.HTTP.Types.Status (statusCode)
import System.Directory (removeFile)

-- | Where streamed output and diagnostics go. The caller owns the terminal and
-- can flush or capture each write. The context and verbosity select the palette
-- and how much reasoning is shown.
data LlmOutput = LlmOutput
  { llmOutputWrite :: String -> IO ()
  , llmOutputErrorLine :: String -> IO ()
  , llmOutputContext :: TurnContext
  , llmOutputVerbosity :: Verbosity
  -- | Terminal width used to lay out Markdown tables.
  , llmOutputWidth :: Int
  -- | Structured recording is independent of what the terminal displays.
  , llmOutputRecord :: TranscriptEvent -> IO ()
  -- | Shared connection pool for direct TCP requests.
  , llmOutputHttp :: HttpClient
  }

-- | Load settings and the positional prompt arguments. File-backed model and
-- system-prompt values are read and removed before parsing succeeds, so they
-- are gone before the shell can run a command.
loadLlmLaunch :: [String] -> IO (Either String (LaunchSettings, [String]))
loadLlmLaunch = loadLlmWith parseLlmLaunchWithFiles

loadLlmWith
  :: ([(FilePath, String)] -> [String] -> Either String a)
  -> [String]
  -> IO (Either String a)
loadLlmWith parse arguments =
  case llmFilePaths arguments of
    Left message -> pure (Left message)
    Right paths -> do
      loaded <- mapM readAndRemove paths
      pure $ do
        files <- sequence loaded
        parse files arguments
  where
    readAndRemove path = do
      contents <- tryReadText path
      removed <- try (removeFile path) :: IO (Either SomeException ())
      pure $ case (contents, removed) of
        (Left exception, _) ->
          Left ("could not read " ++ path ++ ": " ++ displayException exception)
        (Right _, Left exception) ->
          Left ("could not remove " ++ path ++ ": " ++ displayException exception)
        (Right text, Right ()) -> Right (path, Text.unpack text)

    tryReadText :: FilePath -> IO (Either SomeException Text.Text)
    tryReadText path =
      try $ do
        text <- TextIO.readFile path
        -- Force the lazy read so a mid-file error is reported here and no file
        -- handle stays open after the file is removed.
        _ <- evaluate (Text.length text)
        pure text

runLlmWithTools :: LlmOutput -> InterruptFlag -> LlmSettings -> Conversation -> String -> IO LlmResult
runLlmWithTools output interruptFlag settings conversation prompt =
  runLlmWithToolsWithImages output interruptFlag settings conversation prompt []

-- | Send an initial prompt with images. A prompt may be empty when it consists
-- only of images, so the blank check must consider both.
runLlmWithToolsWithImages
  :: LlmOutput
  -> InterruptFlag
  -> LlmSettings
  -> Conversation
  -> String
  -> [ImageAttachment]
  -> IO LlmResult
runLlmWithToolsWithImages output interruptFlag settings conversation prompt images
  | all isSpace prompt && null images = pure emptyLlmResult
  | otherwise =
      runRequest output interruptFlag settings $
        requestBodyForWithImages settings conversation prompt images

-- | Continue a conversation after tool results have been appended.
runLlmContinuation :: LlmOutput -> InterruptFlag -> LlmSettings -> Conversation -> IO LlmResult
runLlmContinuation output interruptFlag settings conversation =
  runRequest output interruptFlag settings $
    continuationBodyFor settings conversation

runRequest :: LlmOutput -> InterruptFlag -> LlmSettings -> Value -> IO LlmResult
runRequest output interruptFlag settings body = do
  interrupted <- isInterrupted interruptFlag
  if interrupted
    then do
      recordInterrupted output
      pure emptyLlmResult
    else do
      result <-
        raceInterruptWith
          "request thread terminated unexpectedly"
          interruptFlag
          (streamCompletion output interruptFlag settings body)
      case result of
        Nothing -> do
          recordInterrupted output
          pure emptyLlmResult
        Just (Left message) -> do
          llmOutputErrorLine output ("llm: " ++ message)
          pure emptyLlmResult
        Just (Right response) -> pure response
  where
    recordInterrupted current =
      llmOutputRecord
        current
        (TranscriptInterrupted (llmOutputContext current))

streamCompletion :: LlmOutput -> InterruptFlag -> LlmSettings -> Value -> IO LlmResult
streamCompletion output interruptFlag settings body =
  case settingSocket settings of
    Just socket ->
      streamCompletionUnix output interruptFlag settings socket (BL.toStrict (Aeson.encode body))
    Nothing -> streamCompletionTcp output interruptFlag settings body

streamCompletionTcp :: LlmOutput -> InterruptFlag -> LlmSettings -> Value -> IO LlmResult
streamCompletionTcp output interruptFlag settings body = do
  let manager = httpManager (llmOutputHttp output)
  initialRequest <- parseRequest (unLlmUrl (settingUrl settings))
  let request =
        initialRequest
          { method = "POST"
          , requestHeaders = [("Content-Type", "application/json")]
          , requestBody = RequestBodyLBS (Aeson.encode body)
          , responseTimeout = responseTimeoutNone
          , redirectCount = 0
          , checkResponse = \_ _ -> pure ()
          }
  withResponse request manager $ \response ->
    handleStreamResponse
      output
      interruptFlag
      (statusCode (responseStatus response))
      (brRead (responseBody response))

-- | Send the request through the host relay's Unix socket. The only bytes that
-- cross into the sandbox are the request body and the relay host's name; the
-- API key stays on the host.
streamCompletionUnix
  :: LlmOutput
  -> InterruptFlag
  -> LlmSettings
  -> FilePath
  -> BS.ByteString
  -> IO LlmResult
streamCompletionUnix output interruptFlag _settings socket body =
  postUnixStream socket body $ \code reader ->
    handleStreamResponse output interruptFlag code reader

handleStreamResponse
  :: LlmOutput
  -> InterruptFlag
  -> Int
  -> IO BS.ByteString
  -> IO LlmResult
handleStreamResponse output interruptFlag code reader
  | code < 200 || code >= 300 = do
      responseBody <- readBodyAtMost errorBodyLimit reader
      let message = Text.unpack (Text.strip (decode responseBody))
      llmOutputErrorLine output ("llm: llama.cpp returned HTTP " ++ show code ++ errorSuffix message)
      pure emptyLlmResult
  | otherwise = do
      (endState, endPresenter) <-
        consumeResponse
          output
          interruptFlag
          reader
          BS.empty
          initialStreamState
          ( initialStreamPresenterInWidth
              (llmOutputWidth output)
              (llmOutputVerbosity output)
              (llmOutputContext output)
          )
      let (_, finalOutput) = finishPresentation endPresenter
      emitText output finalOutput
      interrupted <- isInterrupted interruptFlag
      let result = resultUnlessInterrupted interrupted endState
      unless (interrupted || hasModelOutput result) $
        llmOutputErrorLine output "llm: no response content received"
      pure result

consumeResponse
  :: LlmOutput
  -> InterruptFlag
  -> IO BS.ByteString
  -> BS.ByteString
  -> StreamState
  -> StreamPresenter
  -> IO (StreamState, StreamPresenter)
consumeResponse output interruptFlag reader buffered state presenter = do
  interrupted <- isInterrupted interruptFlag
  if interrupted
    then pure (state, presenter)
    else do
      chunk <- reader
      if BS.null chunk
        then do
          let (lineChunks, remainder) = splitLines buffered
              finalChunks =
                if BS.null remainder
                  then lineChunks
                  else lineChunks ++ [remainder]
          processLines output finalChunks state presenter
        else do
          let (lineChunks, rest) = splitLines (buffered <> chunk)
          next <- processLines output lineChunks state presenter
          if streamDone (fst next)
            then pure next
            else
              uncurry
                (consumeResponse output interruptFlag reader rest)
                next

processLines
  :: LlmOutput
  -> [BS.ByteString]
  -> StreamState
  -> StreamPresenter
  -> IO (StreamState, StreamPresenter)
processLines _ [] state presenter = pure (state, presenter)
processLines output (line : rest) state presenter
  | streamDone state = pure (state, presenter)
  | otherwise =
      processLine output line state presenter
        >>= uncurry (processLines output rest)

processLine
  :: LlmOutput
  -> BS.ByteString
  -> StreamState
  -> StreamPresenter
  -> IO (StreamState, StreamPresenter)
processLine output rawLine state presenter =
  case parseStreamLine rawLine of
    Nothing -> pure (state, presenter)
    Just event -> do
      recordReasoning output event
      let (presenter', text) = presentStreamEvent event presenter
      emitText output text
      maybe
        (pure ())
        (llmOutputErrorLine output . ("llm: " ++) . Text.unpack)
        (eventError event)
      pure (applyStreamEvent event state, presenter')
  where
    recordReasoning current streamEvent =
      case eventReasoning streamEvent of
        Just text
          | not (Text.null text) ->
              llmOutputRecord
                current
                ( TranscriptReasoning
                    (llmOutputContext current)
                    (Text.unpack text)
                )
        _ -> pure ()

emitText :: LlmOutput -> String -> IO ()
emitText output text =
  unless (null text) (llmOutputWrite output text)

-- | Whether a finished stream produced something the model loop can act on.
-- Reasoning alone, an empty content event, or only [DONE] is not output.
hasModelOutput :: LlmResult -> Bool
hasModelOutput result =
  case llmResponseText result of
    Just _ -> True
    Nothing -> not (null (llmToolCalls result))

-- | Error responses are diagnostics, not data. Read a bounded prefix so a
-- misbehaving upstream cannot make the shell buffer an arbitrary body.
errorBodyLimit :: Int
errorBodyLimit = 64 * 1024

errorSuffix :: String -> String
errorSuffix "" = ""
errorSuffix message = ": " ++ message
