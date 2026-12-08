-- | Pure conversation history used to build LLM requests.
module Hutian.Conversation
  ( Conversation
  , ConversationEntry (..)
  , ToolCall (..)
  , ChatMessage (..)
  , emptyConversation
  , appendExchange
  , appendTerminal
  , appendAssistantToolCalls
  , appendToolResult
  , appendResult
  , appendResultWithImages
  , appendUserWithImages
  , abortedToolMessage
  , abortToolCalls
  , requestMessages
  , requestMessagesWithImages
  , continuationMessages
  , completionPrompt
  , completionPromptWithImages
  , completionContinuationPrompt
  ) where

import Data.Char (isSpace)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Hutian.Image (ImageAttachment, imageMarker)
import Hutian.Tool.Error (toolError)

type Conversation = [ConversationEntry]

data ConversationEntry
  = UserEntry String
  | -- | A user message that carries one or more images. The text may be empty
    -- when a tool result is the source of the image.
    UserImagesEntry String [ImageAttachment]
  | AssistantEntry String
  | TerminalEntry String
  | AssistantToolCallEntry String [ToolCall]
  | ToolResultEntry String String
  deriving stock (Eq, Show)

-- | A tool call requested by the assistant. The arguments are the raw JSON
-- string sent by the model, so the conversation can replay it unchanged.
data ToolCall = ToolCall
  { toolCallId :: String
  , toolCallName :: String
  , toolCallArguments :: String
  }
  deriving stock (Eq, Show)

-- | A message in an OpenAI-compatible chat request. The constructors keep
-- role-specific fields together, so a plain message cannot accidentally carry
-- tool metadata.
data ChatMessage
  = SystemMessage String
  | UserMessage String
  | UserImagesMessage String [ImageAttachment]
  | AssistantMessage String
  | AssistantToolCallMessage String [ToolCall]
  | ToolResultMessage String String
  deriving stock (Eq, Show)

{-@ emptyConversation :: {v:Conversation | len v == 0} @-}
emptyConversation :: Conversation
emptyConversation = []

{-@ appendTerminal :: command:String -> conversation:Conversation -> {v:Conversation | len v == len conversation + 1} @-}
appendTerminal :: String -> Conversation -> Conversation
appendTerminal command conversation =
  conversation ++ [TerminalEntry command]

-- | Append an exchange. A non-blank user prompt is retained even when the model
-- produced no usable answer, so an interrupted or empty turn does not disappear
-- from the history. The assistant entry is added only for non-blank text.
{-@ appendExchange :: prompt:String -> answer:Maybe String -> conversation:Conversation ->
      {v:Conversation | len v >= len conversation && len v <= len conversation + 2} @-}
appendExchange :: String -> Maybe String -> Conversation -> Conversation
appendExchange prompt answer conversation =
  withPrompt ++ assistant
  where
    withPrompt
      | all isSpace prompt = conversation
      | otherwise = conversation ++ [UserEntry prompt]
    assistant =
      case answer of
        Just text
          | not (all isSpace text) -> [AssistantEntry text]
        _ -> []

{-@ appendAssistant :: answer:String -> conversation:Conversation ->
      {v:Conversation | len v >= len conversation && len v <= len conversation + 1} @-}
appendAssistant :: String -> Conversation -> Conversation
appendAssistant answer conversation
  | all isSpace answer = conversation
  | otherwise = conversation ++ [AssistantEntry answer]

{-@ appendUser :: prompt:String -> conversation:Conversation ->
      {v:Conversation | len v == len conversation + 1} @-}
appendUser :: String -> Conversation -> Conversation
appendUser prompt conversation = conversation ++ [UserEntry prompt]

-- | Append a user message with images. An attachment-free message is kept as a
-- plain 'UserEntry' so existing request and transcript shapes are unchanged.
appendUserWithImages :: String -> [ImageAttachment] -> Conversation -> Conversation
appendUserWithImages prompt images conversation
  | null images = appendUser prompt conversation
  | otherwise = conversation ++ [UserImagesEntry prompt images]

{-@ appendAssistantToolCalls :: text:String -> calls:[ToolCall] -> conversation:Conversation ->
      {v:Conversation | len v == len conversation + 1} @-}
appendAssistantToolCalls :: String -> [ToolCall] -> Conversation -> Conversation
appendAssistantToolCalls text calls conversation =
  conversation ++ [AssistantToolCallEntry text calls]

{-@ appendToolResult :: callId:String -> output:String -> conversation:Conversation ->
      {v:Conversation | len v == len conversation + 1} @-}
appendToolResult :: String -> String -> Conversation -> Conversation
appendToolResult callId output conversation =
  conversation ++ [ToolResultEntry callId output]

-- | Record one model result. The prompt is present for the first request and
-- absent for follow-up requests after tool results.
{-@ appendResult :: prompt:Maybe String -> answer:Maybe String -> calls:[ToolCall] -> conversation:Conversation ->
      {v:Conversation | len v >= len conversation && len v <= len conversation + 2} @-}
appendResult :: Maybe String -> Maybe String -> [ToolCall] -> Conversation -> Conversation
appendResult prompt answer calls conversation =
  case calls of
    [] ->
      case prompt of
        Just text -> appendExchange text answer conversation
        Nothing -> appendAssistant (fromMaybe "" answer) conversation
    _ ->
      appendAssistantToolCalls (fromMaybe "" answer) calls withPrompt
  where
    withPrompt = maybe conversation (`appendUser` conversation) prompt

-- | 'appendResult' with image attachments for the user prompt. A prompt that is
-- blank but carries images is retained, because the images are the message.
appendResultWithImages
  :: Maybe String
  -> [ImageAttachment]
  -> Maybe String
  -> [ToolCall]
  -> Conversation
  -> Conversation
appendResultWithImages prompt images answer calls conversation
  | null images = appendResult prompt answer calls conversation
  | otherwise =
      case calls of
        [] -> appendAssistant (fromMaybe "" answer) withPrompt
        _ -> appendAssistantToolCalls (fromMaybe "" answer) calls withPrompt
  where
    withPrompt =
      case prompt of
        Just text -> appendUserWithImages text images conversation
        Nothing -> conversation

-- | Append an abort result for every requested call without running any. This
-- keeps an interrupted assistant tool-call message paired with tool results in
-- the conversation history.
{-@ abortToolCalls :: conversation:Conversation -> calls:[ToolCall] ->
      {v:Conversation | len v == len conversation + len calls} @-}
abortToolCalls :: Conversation -> [ToolCall] -> Conversation
abortToolCalls = go
  where
    go current [] = current
    go current (call : rest) =
      go (appendToolResult (toolCallId call) abortedToolMessage current) rest

abortedToolMessage :: String
abortedToolMessage = toolError "the user aborted the LLM turn"

-- | Build the message list for an OpenAI-compatible chat request.
{-@ requestMessages :: systemPrompt:String -> conversation:Conversation -> prompt:String ->
      {v:[ChatMessage] | len v == len conversation + 1 + (if len systemPrompt == 0 then 0 else 1)} @-}
requestMessages :: String -> Conversation -> String -> [ChatMessage]
requestMessages systemPrompt conversation prompt =
  continuationMessages systemPrompt conversation ++ [UserMessage prompt]

-- | Like 'requestMessages', but the new user message carries image parts.
requestMessagesWithImages :: String -> Conversation -> String -> [ImageAttachment] -> [ChatMessage]
requestMessagesWithImages systemPrompt conversation prompt images =
  continuationMessages systemPrompt conversation ++ [userMessageWithImages prompt images]

userMessageWithImages :: String -> [ImageAttachment] -> ChatMessage
userMessageWithImages text [] = UserMessage text
userMessageWithImages text images = UserImagesMessage text images

-- | Build the message list for a follow-up request after tool results. The
-- conversation already ends with the messages that the model needs to see.
{-@ continuationMessages :: systemPrompt:String -> conversation:Conversation ->
      {v:[ChatMessage] | len v == len conversation + (if len systemPrompt == 0 then 0 else 1)} @-}
continuationMessages :: String -> Conversation -> [ChatMessage]
continuationMessages systemPrompt conversation =
  systemMessages ++ map entryMessage conversation
  where
    systemMessages
      | null systemPrompt = []
      | otherwise = [SystemMessage systemPrompt]

entryMessage :: ConversationEntry -> ChatMessage
entryMessage entry =
  case entry of
    UserEntry text -> UserMessage text
    UserImagesEntry text images -> UserImagesMessage text images
    AssistantEntry text -> AssistantMessage text
    TerminalEntry command -> UserMessage (terminalMessage command)
    AssistantToolCallEntry text calls -> AssistantToolCallMessage text calls
    ToolResultEntry callId output -> ToolResultMessage callId output

{-@ terminalMessage :: command:String -> {v:String | len v == len command + 36} @-}
terminalMessage :: String -> String
terminalMessage command =
  "The user ran this terminal command:\n" ++ command

-- | Flatten the same conversation into a prompt for the native completion API.
{-@ completionPrompt :: systemPrompt:String -> conversation:Conversation -> prompt:String ->
      {v:String | len v >= 12} @-}
completionPrompt :: String -> Conversation -> String -> String
completionPrompt systemPrompt conversation prompt =
  renderMessages (requestMessages systemPrompt conversation prompt)

-- | Flatten a prompt that has image attachments. The completion API cannot
-- carry them, so the rendered text names each one.
completionPromptWithImages :: String -> Conversation -> String -> [ImageAttachment] -> String
completionPromptWithImages systemPrompt conversation prompt images =
  renderMessages (requestMessagesWithImages systemPrompt conversation prompt images)

-- | Flatten a tool follow-up into a prompt for the native completion API.
{-@ completionContinuationPrompt :: systemPrompt:String -> conversation:Conversation ->
      {v:String | len v >= 12} @-}
completionContinuationPrompt :: String -> Conversation -> String
completionContinuationPrompt systemPrompt conversation =
  renderMessages (continuationMessages systemPrompt conversation)

renderMessages :: [ChatMessage] -> String
renderMessages messages =
  intercalate "\n\n" (map renderMessage messages) ++ "\n\nAssistant:"
  where
    renderMessage message =
      case message of
        SystemMessage text -> labelled "System" text
        UserMessage text -> labelled "User" text
        UserImagesMessage text images -> labelled "User" (text ++ imageSuffix images)
        AssistantMessage text -> labelled "Assistant" text
        AssistantToolCallMessage text _ -> labelled "Assistant" text
        ToolResultMessage _ output -> labelled "Tool" output
    labelled role text = role ++ ": " ++ text

-- | Completion endpoints cannot carry images, so a flattened prompt names them
-- instead. This only affects the legacy completion shape; chat requests send
-- the actual image parts.
imageSuffix :: [ImageAttachment] -> String
imageSuffix [] = ""
imageSuffix images =
  "\n"
    ++ unlines (map imageMarker images)
