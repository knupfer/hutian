{-# LANGUAGE OverloadedStrings #-}
{-@ LIQUID "--no-termination" @-}

-- | Pure stream protocol handling: server-sent event parsing, tool-call
-- assembly, and the accumulator that produces a model result. Nothing here
-- writes to the terminal; "Hutian.Llm.Presentation" renders the events.
module Hutian.Llm.Stream
  ( LlmResult (..)
  , emptyLlmResult
  , StreamEvent (StreamEvent, eventReasoning, eventContent, eventError, eventToolCalls)
  , ToolCallDelta (ToolCallDelta)
  , ToolCallAccumulator
  , parseStreamLine
  , splitLines
  , extractContent
  , extractReasoning
  , extractError
  , extractToolCalls
  , mergeToolCallDeltas
  , toolCallsFromAccumulator
  , isStop
  , decode
  , StreamState
  , initialStreamState
  , streamAnswerText
  , streamSawData
  , streamDone
  , applyStreamEvent
  , resultFromState
  , resultUnlessInterrupted
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (Value (Null, Object, String))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Word (Word8)
import Hutian.Conversation (ToolCall (..))
import Hutian.Json
  ( decodeUtf8LenientText
  , jsonInt
  , jsonText
  , lookupBoolField
  , lookupField
  , lookupObject
  , lookupObjectArray
  , lookupTextField
  )

-- | The result of one streaming LLM request.
data LlmResult = LlmResult
  { llmResponseText :: Maybe String
  , llmToolCalls :: [ToolCall]
  }
  deriving stock (Eq, Show)

emptyLlmResult :: LlmResult
emptyLlmResult = LlmResult Nothing []

-- | One streaming fragment of a tool call. The first fragment usually carries
-- the id and function name; later fragments append to the arguments.
data ToolCallDelta = ToolCallDelta
  { toolCallDeltaIndex :: Int
  , toolCallDeltaId :: Maybe Text.Text
  , toolCallDeltaName :: Maybe Text.Text
  , toolCallDeltaArguments :: Maybe Text.Text
  }
  deriving stock (Eq, Show)

-- | A parsed server-sent event from a streaming response.
data StreamEvent = StreamEvent
  { eventReasoning :: Maybe Text.Text
  , eventContent :: Maybe Text.Text
  , eventError :: Maybe Text.Text
  , eventToolCalls :: [ToolCallDelta]
  , eventStop :: Bool
  }
  deriving stock (Eq, Show)

-- | The pure accumulator for one streaming response. It keeps only what the
-- result needs; rendering state lives in "Hutian.Llm.Presentation".
--
-- Content and tool-call arguments arrive one fragment at a time. Both are kept
-- as reversed chunk lists and joined once when the result is built, so a long
-- answer or a large tool-call argument costs linear time instead of copying the
-- accumulated prefix on every fragment.
data StreamState = StreamState
  { streamAnswerChunks :: [Text.Text]
  , streamToolCalls :: IntMap.IntMap ToolCallAccumulator
  , streamSawData :: Bool
  , streamDone :: Bool
  }

initialStreamState :: StreamState
initialStreamState =
  StreamState
    { streamAnswerChunks = []
    , streamToolCalls = IntMap.empty
    , streamSawData = False
    , streamDone = False
    }

-- | The answer text accumulated so far. The chunks are joined only when the
-- text is requested, not once per streamed fragment.
streamAnswerText :: StreamState -> Text.Text
streamAnswerText = Text.concat . reverse . streamAnswerChunks

-- | Add one content fragment to the reversed answer chunks.
appendAnswerChunk :: Maybe Text.Text -> [Text.Text] -> [Text.Text]
appendAnswerChunk Nothing chunks = chunks
appendAnswerChunk (Just text) chunks
  | Text.null text = chunks
  | otherwise = text : chunks

-- | Apply one parsed event to the accumulator. Presentation is deliberately
-- separate so the protocol can be tested without a terminal.
applyStreamEvent :: StreamEvent -> StreamState -> StreamState
applyStreamEvent event state =
  state
    { streamAnswerChunks =
        appendAnswerChunk (eventContent event) (streamAnswerChunks state)
    , streamToolCalls =
        mergeToolCallDeltas (streamToolCalls state) (eventToolCalls event)
    , streamSawData = True
    , streamDone = streamDone state || eventStop event
    }

resultFromState :: StreamState -> LlmResult
resultFromState state =
  LlmResult
    { llmResponseText = responseText
    , llmToolCalls = toolCallsFromAccumulator (streamToolCalls state)
    }
  where
    answer = streamAnswerText state
    -- Empty content is not an answer. Returning 'Nothing' here keeps a
    -- reasoning-only, stop-only, or incomplete stream from looking like a
    -- successful empty answer.
    responseText
      | Text.null answer = Nothing
      | otherwise = Just (Text.unpack answer)

-- | Publish a stream result, but never expose partial tool calls when the
-- stream was interrupted. Their argument JSON may be truncated, and executing
-- a half-received command is exactly what the interrupt was meant to prevent.
resultUnlessInterrupted :: Bool -> StreamState -> LlmResult
resultUnlessInterrupted interrupted state
  | interrupted = emptyLlmResult
  | otherwise = resultFromState state

splitLines :: BS.ByteString -> ([BS.ByteString], BS.ByteString)
splitLines = go []
  where
    go acc input =
      case BS.elemIndex 10 input of
        Nothing -> (reverse acc, input)
        Just index ->
          let (line, rest) = BS.splitAt index input
           in go (line : acc) (BS.drop 1 rest)

-- | Parse one SSE line, or a bare JSON line, into a stream event.
parseStreamLine :: BS.ByteString -> Maybe StreamEvent
parseStreamLine rawLine
  | BS.null line = Nothing
  | "data:" `BS.isPrefixOf` line = parsePayload (Text.strip (decode (BS.drop 5 line)))
  | otherwise = parsePayload (Text.strip (decode line))
  where
    line = BS.dropWhileEnd isCarriageReturn rawLine

parsePayload :: Text.Text -> Maybe StreamEvent
parsePayload payload
  | payload == "[DONE]" = Just (StreamEvent Nothing Nothing Nothing [] True)
  | otherwise =
      case Aeson.decodeStrict' (TextEncoding.encodeUtf8 payload) of
        Just (Object value) ->
          Just
            StreamEvent
              { eventReasoning = extractReasoning value
              , eventContent = extractContent value
              , eventError = extractError value
              , eventToolCalls = extractToolCalls value
              , eventStop = isStop value
              }
        _ -> Nothing

isCarriageReturn :: Word8 -> Bool
isCarriageReturn = (== 13)

extractContent :: KeyMap.KeyMap Value -> Maybe Text.Text
extractContent value =
  lookupTextField "content" value
    <|> listToMaybe (mapMaybe (lookupTextField "content") (deltas value))

extractReasoning :: KeyMap.KeyMap Value -> Maybe Text.Text
extractReasoning value =
  firstString reasoningKeys value
    <|> listToMaybe (mapMaybe (firstString reasoningKeys) (deltas value))
  where
    reasoningKeys = ["reasoning_content", "reasoning", "thinking"]

extractError :: KeyMap.KeyMap Value -> Maybe Text.Text
extractError value =
  case lookupField "error" value of
    Just (String message) -> Just message
    Just (Object nested) ->
      lookupTextField "message" nested
        <|> Just (Text.pack (jsonText (Object nested)))
    _ -> Nothing

-- | Extract tool-call fragments from either a bare delta object or the deltas
-- nested under @choices@.
extractToolCalls :: KeyMap.KeyMap Value -> [ToolCallDelta]
extractToolCalls value =
  indexedToolCalls 0 (toolCallObjects value)
    ++ concatMap (indexedToolCalls 0 . toolCallObjects) (deltas value)

indexedToolCalls :: Int -> [KeyMap.KeyMap Value] -> [ToolCallDelta]
indexedToolCalls start objects =
  [ ToolCallDelta
      { toolCallDeltaIndex = fromMaybe (start + offset) (lookupIndex call)
      , toolCallDeltaId = lookupTextField "id" call
      , toolCallDeltaName = lookupFunctionString "name" call
      , toolCallDeltaArguments = lookupFunctionString "arguments" call
      }
  | (offset, call) <- zip [0 ..] objects
  ]

toolCallObjects :: KeyMap.KeyMap Value -> [KeyMap.KeyMap Value]
toolCallObjects = lookupObjectArray "tool_calls"

lookupIndex :: KeyMap.KeyMap Value -> Maybe Int
lookupIndex fields = do
  value <- lookupField "index" fields
  index <- jsonInt value
  if index >= 0 then Just index else Nothing

lookupFunctionString :: Text.Text -> KeyMap.KeyMap Value -> Maybe Text.Text
lookupFunctionString key fields =
  lookupObject "function" fields >>= lookupTextField key

-- | Fragments of one streamed tool call. Arguments are kept newest first, so
-- each arriving fragment is a constant-time cons and the final string is built
-- once by 'toolCallsFromAccumulator'.
data ToolCallAccumulator = ToolCallAccumulator
  { accumulatorId :: String
  , accumulatorName :: String
  , accumulatorArgumentChunks :: [Text.Text]
  }

emptyToolCallAccumulator :: ToolCallAccumulator
emptyToolCallAccumulator = ToolCallAccumulator "" "" []

-- | Merge streamed tool-call fragments by their index. A sparse or
-- out-of-order index must not create placeholder calls or shift later ones,
-- so the accumulator is keyed by index and compacted only when the stream is
-- finished.
mergeToolCallDeltas
  :: IntMap.IntMap ToolCallAccumulator
  -> [ToolCallDelta]
  -> IntMap.IntMap ToolCallAccumulator
mergeToolCallDeltas = foldl' mergeOne
  where
    mergeOne accumulated delta =
      IntMap.alter
        (Just . applyDelta . fromMaybe emptyToolCallAccumulator)
        (toolCallDeltaIndex delta)
        accumulated
      where
        applyDelta existing =
          existing
            { accumulatorId = preferText (accumulatorId existing) (toolCallDeltaId delta)
            , accumulatorName = preferText (accumulatorName existing) (toolCallDeltaName delta)
            , accumulatorArgumentChunks =
                case toolCallDeltaArguments delta of
                  Just text | not (Text.null text) ->
                    text : accumulatorArgumentChunks existing
                  _ -> accumulatorArgumentChunks existing
            }

-- | Build the final tool calls from their accumulated fragments, keeping index
-- order. A call whose name fragment was lost or never sent cannot be planned,
-- so it is dropped.
toolCallsFromAccumulator :: IntMap.IntMap ToolCallAccumulator -> [ToolCall]
toolCallsFromAccumulator accumulators =
  [ ToolCall
      (accumulatorId accumulator)
      (accumulatorName accumulator)
      (arguments accumulator)
  | accumulator <- IntMap.elems accumulators
  , not (null (accumulatorName accumulator))
  ]
  where
    arguments accumulator =
      Text.unpack (Text.concat (reverse (accumulatorArgumentChunks accumulator)))

preferText :: String -> Maybe Text.Text -> String
preferText current Nothing = current
preferText current (Just text)
  | Text.null text = current
  | otherwise = Text.unpack text

isStop :: KeyMap.KeyMap Value -> Bool
isStop value =
  lookupBoolField "stop" value || any choiceFinished (choices value)
  where
    choiceFinished choice =
      case lookupField "finish_reason" choice of
        Nothing -> False
        Just Null -> False
        Just _ -> True

-- | The choice objects of a streaming response.
choices :: KeyMap.KeyMap Value -> [KeyMap.KeyMap Value]
choices = lookupObjectArray "choices"

-- | The non-empty delta objects of a streaming response.
deltas :: KeyMap.KeyMap Value -> [KeyMap.KeyMap Value]
deltas = mapMaybe (lookupObject "delta") . choices

firstString :: [Text.Text] -> KeyMap.KeyMap Value -> Maybe Text.Text
firstString keys fields = listToMaybe (mapMaybe (`lookupTextField` fields) keys)

decode :: BS.ByteString -> Text.Text
decode = decodeUtf8LenientText
