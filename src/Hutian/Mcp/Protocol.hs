{-# LANGUAGE OverloadedStrings #-}

-- | Pure MCP protocol helpers: JSON-RPC messages, tool discovery decoding,
-- result formatting, and server-sent event payloads. The HTTP client lives in
-- "Hutian.Mcp".
module Hutian.Mcp.Protocol
  ( McpError (..)
  , McpToolOutcome (..)
  , decodeSsePayloads
  , mcpCallToolRequest
  , mcpErrorText
  , mcpHandlerName
  , mcpInitializeRequest
  , mcpInitializedNotification
  , mcpListToolsRequest
  , mcpProtocolVersion
  , mcpServerPrefix
  , mcpFunctionTool
  , mcpToolDisplayName
  , mcpToolFunctionName
  , mcpToolOutcome
  , parseTools
  , protocolError
  , sanitizeName
  , selectJsonRpcResponse
  ) where

import Data.Aeson
  ( Value (Object, String)
  , object
  , (.=)
  )
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAlphaNum, isAscii, isSpace)
import Data.List (intercalate)
import qualified Data.Text as Text
import Hutian.Context (sanitizeLabelText)
import Hutian.Image
  ( ImageAttachment
  , imageAttachmentFromBase64
  , maxImagesPerToolResult
  )
import Hutian.Json
  ( jsonInt
  , jsonText
  , lookupArray
  , lookupBoolField
  , lookupField
  , lookupObject
  , lookupTextField
  )
import Hutian.Tool.Catalog (McpTool (..))
import Hutian.Tool.Schema (FunctionTool, functionTool)
import Hutian.Version (hutianVersion)

-- | The protocol revision used for Streamable HTTP servers.
mcpProtocolVersion :: String
mcpProtocolVersion = "2024-11-05"

-- | A transport, HTTP, or protocol failure. Keeping it typed lets callers show
-- the same text while tests assert the failure kind.
data McpError
  = McpHttpError Int String
  | McpTransportError String
  | McpProtocolError String
  deriving stock (Eq, Show)

mcpErrorText :: McpError -> String
mcpErrorText (McpHttpError status body) =
  "HTTP " ++ show status ++ (if null body then "" else ": " ++ body)
mcpErrorText (McpTransportError message) = message
mcpErrorText (McpProtocolError message) = message

-- | The result of a tool call that reached the server. A tool-level failure is
-- distinct from a transport or protocol failure: the server answered, but the
-- tool itself reported that it failed. Callers must not run result handlers for
-- 'McpToolFailed'.
data McpToolOutcome
  = McpToolSucceeded String [ImageAttachment]
  | McpToolFailed String [ImageAttachment]
  deriving stock (Eq, Show)

mcpInitializeRequest :: Int -> Value
mcpInitializeRequest identifier =
  object
    [ "jsonrpc" .= ("2.0" :: String)
    , "id" .= identifier
    , "method" .= ("initialize" :: String)
    , "params"
        .= object
          [ "protocolVersion" .= mcpProtocolVersion
          , "capabilities" .= object []
          , "clientInfo"
              .= object
                [ "name" .= ("hutian" :: String)
                , "version" .= hutianVersion
                ]
          ]
    ]

mcpInitializedNotification :: Value
mcpInitializedNotification =
  object
    [ "jsonrpc" .= ("2.0" :: String)
    , "method" .= ("notifications/initialized" :: String)
    ]

mcpListToolsRequest :: Int -> Value
mcpListToolsRequest identifier =
  object
    [ "jsonrpc" .= ("2.0" :: String)
    , "id" .= identifier
    , "method" .= ("tools/list" :: String)
    , "params" .= object []
    ]

mcpCallToolRequest :: Int -> String -> Value -> Value
mcpCallToolRequest identifier toolName arguments =
  object
    [ "jsonrpc" .= ("2.0" :: String)
    , "id" .= identifier
    , "method" .= ("tools/call" :: String)
    , "params"
        .= object
          [ "name" .= toolName
          , "arguments" .= arguments
          ]
    ]

-- | The model-facing prefix reserved for one MCP server. Every tool from that
-- server starts with this prefix. Server prefixes must be prefix-free: if one
-- prefix contains another, a tool name from the shorter server can complete the
-- longer prefix and collide with a tool from that server.
mcpServerPrefix :: String -> String
mcpServerPrefix serverName =
  "mcp__" ++ sanitizeName serverName ++ "__"

-- | The model-facing name of one MCP tool. The server prefix avoids collisions
-- with built-in tools and with other MCP servers once the configuration
-- validation has made the prefixes prefix-free.
mcpToolFunctionName :: String -> String -> String
mcpToolFunctionName serverName toolName =
  mcpServerPrefix serverName ++ sanitizeName toolName

-- | The dotted label used in prompts for one MCP tool. Display text keeps the
-- server's real names; only the API-facing function name is sanitized. Control
-- characters are still removed because a server chooses its tool names.
mcpToolDisplayName :: String -> String -> String
mcpToolDisplayName serverName toolName =
  "mcp." ++ sanitizeLabelText serverName ++ "." ++ sanitizeLabelText toolName

-- | The path of the result handler for one concrete MCP tool. The handler is a
-- child of the tool call, so its prompts nest under the tool instead of a
-- sibling @handlers@ namespace.
mcpHandlerName :: String -> String -> String
mcpHandlerName serverName toolName =
  mcpToolDisplayName serverName toolName ++ ".handler"

sanitizeName :: String -> String
sanitizeName text =
  case map replace text of
    "" -> "unnamed"
    cleaned -> cleaned
  where
    replace character
      | isAscii character && (isAlphaNum character || character == '_' || character == '-') =
          character
      | otherwise = '_'

mcpFunctionTool :: String -> McpTool -> FunctionTool
mcpFunctionTool serverName tool =
  functionTool
    (mcpToolFunctionName serverName (mcpToolName tool))
    (mcpToolDescription tool)
    (mcpToolInputSchema tool)

-- | Decode a JSON-RPC response and return its @result@.
parseJsonRpcResult :: Int -> Value -> Either McpError Value
parseJsonRpcResult expected value =
  case value of
    Object fields ->
      case lookupField "error" fields of
        Just errorValue ->
          Left (McpProtocolError ("MCP error: " ++ errorText errorValue))
        Nothing ->
          case responseId value of
            Nothing -> protocolError "MCP response is missing an id"
            Just actual
              | actual /= expected ->
                  protocolError "MCP response id did not match"
              | otherwise ->
                  case lookupField "result" fields of
                    Just result -> Right result
                    Nothing ->
                      protocolError "MCP response is missing a result"
    _ -> protocolError "MCP response is not an object"

-- | Pick the response matching the request id out of an SSE message list.
selectJsonRpcResponse :: Int -> [Value] -> Either McpError Value
selectJsonRpcResponse expected = go
  where
    go [] = protocolError "MCP response did not arrive"
    go (value : rest)
      | responseId value == Just expected = parseJsonRpcResult expected value
      | otherwise = go rest

responseId :: Value -> Maybe Int
responseId (Object fields) =
  lookupField "id" fields >>= jsonInt
responseId _ = Nothing

errorText :: Value -> String
errorText (Object fields) =
  case lookupTextField "message" fields of
    Just message -> Text.unpack message
    _ -> jsonText (Object fields)
errorText value = jsonText value

protocolError :: String -> Either McpError a
protocolError = Left . McpProtocolError

-- | Decode the @tools/list@ result into the tools Hutian advertises.
parseTools :: Value -> Either McpError [McpTool]
parseTools value =
  case value of
    Object fields ->
      case lookupArray "tools" fields of
        Just tools -> traverse parseTool tools
        Nothing -> protocolError "MCP tools/list result is missing tools"
    _ -> protocolError "MCP tools/list result is not an object"

-- | The name checks stay explicit so each malformed shape keeps its own
-- message; the remaining fields use the 'FromJSON' instance.
parseTool :: Value -> Either McpError McpTool
parseTool tool@(Object fields) =
  case lookupField "name" fields of
    Nothing -> protocolError "MCP tool is missing a name"
    Just (String name)
      | Text.null name -> protocolError "MCP tool name is empty"
    _ ->
      case Aeson.fromJSON tool of
        Aeson.Success parsed -> Right parsed
        Aeson.Error message -> protocolError ("invalid MCP tool: " ++ message)
parseTool _ = protocolError "MCP tool is not an object"

-- | Turn a @tools/call@ result into a typed outcome. MCP servers return one or
-- more content parts. Text and resource parts become text, image parts become
-- attachments, and other content types are labelled without copying their
-- payload. A server-reported @isError@ result becomes 'McpToolFailed', so
-- callers can bypass result handlers and record a failed tool call.
mcpToolOutcome :: Value -> Either McpError McpToolOutcome
mcpToolOutcome value =
  case value of
    Object fields -> do
      let parts = maybe [] (map contentPart) (lookupArray "content" fields)
          content = map fst parts
          images = take maxImagesPerToolResult (concatMap snd parts)
          structured =
            maybe "" jsonText (lookupField "structuredContent" fields)
          text
            | null content = structured
            | otherwise = intercalate "\n" content
      pure $
        if lookupBoolField "isError" fields
          then McpToolFailed ("MCP tool error: " ++ text) images
          else McpToolSucceeded text images
    _ -> protocolError "MCP tool result is not an object"

-- | Unwrap one content block into model-visible text and any attachments. The
-- base64 payload never becomes text; a compact marker stands in for it.
contentPart :: Value -> (String, [ImageAttachment])
contentPart (Object fields) =
  case lookupTextField "type" fields of
    Just "text" -> (maybe "" Text.unpack (lookupTextField "text" fields), [])
    Just "image" -> imagePart fields
    Just "resource" ->
      ( case lookupObject "resource" fields of
          Just resource ->
            maybe
              (jsonText (Object fields))
              Text.unpack
              (lookupTextField "text" resource)
          _ -> jsonText (Object fields)
      , []
      )
    Just contentType ->
      ("[MCP " ++ Text.unpack contentType ++ " content]", [])
    _ -> (jsonText (Object fields), [])
  where
    imagePart values =
      case (lookupTextField "data" values, lookupTextField "mimeType" values) of
        (Just payload, Just mime) ->
          case imageAttachmentFromBase64 "MCP image" (Text.unpack mime) payload of
            Right image -> ("[image attached: " ++ Text.unpack mime ++ "]", [image])
            Left message -> ("[MCP image content not attached: " ++ message ++ "]", [])
        _ -> ("[MCP image content without data or MIME type]", [])
contentPart value = (jsonText value, [])
-- | Extract every non-empty @data:@ payload from a server-sent event body.
-- MCP responses are one JSON document per event; multi-line data fields are
-- joined. Servers also send comment or keep-alive events with empty data, which
-- are not JSON-RPC responses.
decodeSsePayloads :: BS.ByteString -> [BS.ByteString]
decodeSsePayloads body = go (BS8.lines body) [] []
  where
    go [] current done = reverse (finish current done)
    go (rawLine : rest) current done =
      let line = BS.dropWhileEnd (== 13) rawLine
       in if BS.null line
            then go rest [] (finish current done)
            else
              case BS.stripPrefix "data:" line of
                Just payload ->
                  go rest (BS.dropWhile (== 32) payload : current) done
                Nothing -> go rest current done
    finish [] done = done
    finish current done =
      let payload = BS.intercalate "\n" (reverse current)
       in if BS8.all isSpace payload
            then done
            else payload : done
