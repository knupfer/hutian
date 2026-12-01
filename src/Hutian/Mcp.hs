{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | HTTP client for remote MCP servers. Discovery happens before a model turn;
-- tool calls use the session id from that handshake. The session cache is the
-- only owner of session state, so a discovered server cannot carry a stale
-- duplicate. Calls to one server share that session and may run concurrently;
-- only a session refresh is serialized.
module Hutian.Mcp
  ( discoverMcpServers
  , McpSessionCache
  , newMcpSessionCache
  , McpToolOutcome (..)
  , lookupMcpSession
  , callMcpToolWithSessions
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
  ( MVar
  , modifyMVar
  , modifyMVar_
  , newEmptyMVar
  , newMVar
  , putMVar
  , readMVar
  , takeMVar
  , withMVar
  )
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (forM)
import Data.Aeson (Value (..))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (intercalate, isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Hutian.Http.Body (readBodyAtMost)
import Hutian.Http.Client (HttpClient, httpManager)
import Hutian.Http.Error (trySync)
import Hutian.Json (decodeUtf8Lenient)
import Hutian.Mcp.Protocol
  ( McpError (..)
  , McpToolOutcome (..)
  , decodeSsePayloads
  , mcpCallToolRequest
  , mcpErrorText
  , mcpInitializeRequest
  , mcpInitializedNotification
  , mcpListToolsRequest
  , mcpProtocolVersion
  , mcpToolFunctionName
  , mcpToolOutcome
  , parseTools
  , protocolError
  , selectJsonRpcResponse
  )
import Hutian.Policy (ToolPolicy (..))
import Hutian.Tool.Catalog
  ( McpServer (..)
  , McpSessionId
  , McpTool (..)
  , mcpSessionIdFromString
  , mcpSessionIdText
  )
import Hutian.Tool.Config (HandlerConfigs (..), McpServerConfig (..))
import Network.HTTP.Client
  ( Manager
  , Request (..)
  , RequestBody (RequestBodyLBS)
  , Response (..)
  , brRead
  , parseRequest
  , responseTimeoutMicro
  , withResponse
  )
import Network.HTTP.Types.Header (HeaderName, hContentType)
import Network.HTTP.Types.Status (statusCode)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)

-- | MCP requires that a request id has not been used before within the same
-- session. Tool calls share the session from discovery and run concurrently,
-- so a fixed id makes a transport that routes responses by id, as Streamable
-- HTTP does, deliver one response to the wrong request and leave the others
-- waiting on their streams until the body deadline. A process-wide counter
-- also covers discovery, which runs before the session cache is used.
{-# NOINLINE mcpRequestIdCounter #-}
mcpRequestIdCounter :: IORef Int
mcpRequestIdCounter = unsafePerformIO (newIORef 1)

nextMcpRequestId :: IO Int
nextMcpRequestId =
  atomicModifyIORef' mcpRequestIdCounter $ \current ->
    let next = current + 1
     in (next, current)

-- | Discover every configured MCP server concurrently. Results keep the
-- configuration order so the advertised tool order is stable. A server that
-- fails to answer does not hold up the others, and an unexpected exception is
-- rethrown only after every thread has been joined. The session cache is the
-- only owner of session ids; discovery stores what the handshake returned.
discoverMcpServers :: McpSessionCache -> (String -> IO ()) -> [McpServerConfig] -> IO [McpServer]
discoverMcpServers sessions report configs = do
  slots <- forM configs $ \config -> do
    slot <- newEmptyMVar
    _ <- forkIO $ do
      outcome <-
        try (discoverServer sessions report config)
          :: IO (Either SomeException McpServer)
      putMVar slot outcome
    pure slot
  outcomes <- mapM takeMVar slots
  mapM (either throwIO pure) outcomes

discoverServer :: McpSessionCache -> (String -> IO ()) -> McpServerConfig -> IO McpServer
discoverServer sessions report config
  | mcpServerPolicy config == ToolDeny = pure (emptyServer config)
  | otherwise = do
      let manager = httpManager (cacheHttp sessions)
          key = mcpServerUrl config
      initialized <- initializeServer manager config
      case initialized of
        Left failure -> reportFailure failure >> pure (emptyServer config)
        Right session -> do
          storeMcpSession sessions key session
          listId <- nextMcpRequestId
          listed <-
            postMcp manager config session listId (mcpListToolsRequest listId)
          case listed of
            Left failure -> do
              reportFailure failure
              pure (McpServer config [])
            Right (session', result) -> do
              storeMcpSession sessions key (session' <|> session)
              case parseTools result of
                Left failure -> do
                  reportFailure failure
                  pure (McpServer config [])
                Right tools -> do
                  let (uniqueTools, duplicates) = uniqueMcpTools config tools
                  mapM_ (reportDuplicate report config) duplicates
                  reportUnknownHandlers report config uniqueTools
                  pure (McpServer config uniqueTools)
  where
    reportFailure failure =
      report ("mcp " ++ mcpServerName config ++ ": " ++ mcpErrorText failure)

-- | Initialize one server and send the initialized notification. Returns the
-- session id the server assigned, if any.
initializeServer :: Manager -> McpServerConfig -> IO (Either McpError (Maybe McpSessionId))
initializeServer manager config = do
  identifier <- nextMcpRequestId
  initialized <-
    postMcp manager config Nothing identifier (mcpInitializeRequest identifier)
  case initialized of
    Left failure -> pure (Left failure)
    Right (session, _) -> do
      notification <-
        postNotification
          manager
          config
          session
          mcpInitializedNotification
      case notification of
        Left failure -> pure (Left failure)
        Right notifiedSession ->
          pure (Right (notifiedSession <|> session))

emptyServer :: McpServerConfig -> McpServer
emptyServer config = McpServer config []

-- | Report handler keys that do not match a tool discovered on the server.
-- The handler stays in the configuration but never runs.
reportUnknownHandlers :: (String -> IO ()) -> McpServerConfig -> [McpTool] -> IO ()
reportUnknownHandlers report config tools =
  mapM_ reportMissing (Map.toList (unHandlerConfigs (mcpHandlers config)))
  where
    known = map mcpToolName tools
    reportMissing (name, _)
      | name `elem` known = pure ()
      | otherwise =
          report
            ( "mcp "
                ++ mcpServerName config
                ++ ": handlers."
                ++ name
                ++ " is configured but the server has no tool named "
                ++ show name
                ++ knownTools
                ++ "; the result handler is ignored"
            )
    knownTools =
      case known of
        [] -> "; the server exposes no tools"
        _ -> "; known tools: " ++ intercalate ", " (map show known)

-- | Keep the first tool for every API-facing name. Two remote tools can
-- sanitize to the same function name, and advertising both would make the
-- model's call ambiguous.
uniqueMcpTools :: McpServerConfig -> [McpTool] -> ([McpTool], [McpTool])
uniqueMcpTools config = go Set.empty
  where
    go _ [] = ([], [])
    go seen (tool : rest)
      | Set.member key seen =
          let (unique, duplicates) = go seen rest
           in (unique, tool : duplicates)
      | otherwise =
          let (unique, duplicates) = go (Set.insert key seen) rest
           in (tool : unique, duplicates)
      where
        key = mcpToolFunctionName (mcpServerName config) (mcpToolName tool)

reportDuplicate :: (String -> IO ()) -> McpServerConfig -> McpTool -> IO ()
reportDuplicate report config tool =
  report
    ( "mcp "
        ++ mcpServerName config
        ++ ": tool "
        ++ show (mcpToolName tool)
        ++ " has the same API name as an earlier tool; only the first is advertised"
    )

-- | The latest session id for each server URL, plus one lock per URL. A server
-- may close an idle session, so recovery replaces the stale id for every later
-- call instead of re-initializing on each tool call. Tool calls run
-- concurrently; the per-server lock only makes one refresh single-flight, so
-- waiters share the replacement session instead of initializing again.
data McpSessionCache = McpSessionCache
  { cacheSessions :: MVar (Map.Map String (Maybe McpSessionId))
  , cacheLocks :: MVar (Map.Map String (MVar ()))
  , cacheHttp :: HttpClient
  }

newMcpSessionCache :: HttpClient -> IO McpSessionCache
newMcpSessionCache http =
  McpSessionCache
    <$> newMVar Map.empty
    <*> newMVar Map.empty
    <*> pure http

sessionKey :: McpServer -> String
sessionKey = mcpServerUrl . mcpServerConfig

-- | Look up the session for one server URL. Discovery stores an entry for every
-- server it reaches, so an absent entry means the server has no session id.
lookupMcpSession :: McpSessionCache -> String -> IO (Maybe McpSessionId)
lookupMcpSession cache key = do
  sessions <- readMVar (cacheSessions cache)
  pure (Map.findWithDefault Nothing key sessions)

storeMcpSession :: McpSessionCache -> String -> Maybe McpSessionId -> IO ()
storeMcpSession cache key session =
  modifyMVar_ (cacheSessions cache) (pure . Map.insert key session)

-- | Run an action under the server's refresh lock. Tool calls do not take this
-- lock; it only makes concurrent session refreshes single-flight.
withServerLock :: McpSessionCache -> String -> IO a -> IO a
withServerLock cache key action = do
  lock <-
    modifyMVar (cacheLocks cache) $ \locks ->
      case Map.lookup key locks of
        Just existing -> pure (locks, existing)
        Nothing -> do
          created <- newMVar ()
          pure (Map.insert key created locks, created)
  withMVar lock (const action)

-- | Call one discovered MCP tool and return its typed outcome. A Streamable
-- HTTP server answers 404 after it closes an idle session; in that case a new
-- handshake replaces the cached session and the call is retried once. Calls to
-- the same server run concurrently; only the session refresh is serialized, so
-- every caller that noticed the same stale session shares one replacement.
callMcpToolWithSessions
  :: McpSessionCache
  -> McpServer
  -> McpTool
  -> Value
  -> IO (Either McpError McpToolOutcome)
callMcpToolWithSessions cache server tool arguments = do
  let manager = httpManager (cacheHttp cache)
  session <- lookupMcpSession cache key
  firstId <- nextMcpRequestId
  first <- postMcp manager config session firstId (request firstId)
  case first of
    Left failure
      | Just stale <- session
      , expiredSession failure -> do
          refreshed <- refreshMcpSession cache manager server stale
          case refreshed of
            Left refreshFailure ->
              pure
                ( Left
                    ( McpProtocolError
                        ( "session refresh failed: "
                            ++ mcpErrorText refreshFailure
                            ++ " (original request: "
                            ++ mcpErrorText failure
                            ++ ")"
                        )
                    )
                )
            Right newSession -> do
              retryId <- nextMcpRequestId
              retried <- postMcp manager config newSession retryId (request retryId)
              case retried of
                Left retryFailure -> pure (Left retryFailure)
                Right (session', value) ->
                  finish (session' <|> newSession) value
    Left failure -> pure (Left failure)
    Right (session', value) -> finish (session' <|> session) value
  where
    config = mcpServerConfig server
    key = sessionKey server
    request identifier = mcpCallToolRequest identifier (mcpToolName tool) arguments

    finish session value = do
      storeMcpSession cache key session
      pure (mcpToolOutcome value)

    -- The MCP Streamable HTTP transport requires a client to start a new
    -- session when a request that carried a session id gets 404 Not Found.
    expiredSession (McpHttpError 404 _) = True
    expiredSession _ = False

-- | Replace an expired session. The per-server lock makes the refresh
-- single-flight: a call that waited for another refresh reuses the session that
-- refresh stored instead of initializing a second one.
refreshMcpSession
  :: McpSessionCache
  -> Manager
  -> McpServer
  -> McpSessionId
  -> IO (Either McpError (Maybe McpSessionId))
refreshMcpSession cache manager server stale =
  withServerLock cache key $ do
    current <- lookupMcpSession cache key
    if current /= Just stale
      then pure (Right current)
      else do
        refreshed <- initializeServer manager (mcpServerConfig server)
        case refreshed of
          Left failure -> pure (Left failure)
          Right newSession -> do
            storeMcpSession cache key newSession
            pure (Right newSession)
  where
    key = sessionKey server

-- * HTTP transport

data McpHttpReply = McpHttpReply
  { mcpHttpSession :: Maybe McpSessionId
  , mcpHttpContentType :: String
  , mcpHttpBody :: BS.ByteString
  }

-- | Send one JSON-RPC request and return the session id plus the unwrapped
-- result. Non-2xx responses and malformed bodies become typed errors.
postMcp
  :: Manager
  -> McpServerConfig
  -> Maybe McpSessionId
  -> Int
  -> Value
  -> IO (Either McpError (Maybe McpSessionId, Value))
postMcp manager config session expectedId message = do
  raw <- postMcpRaw manager config session message
  pure $ do
    reply <- raw
    values <- responseValues reply
    result <- selectJsonRpcResponse expectedId values
    pure (mcpHttpSession reply, result)

-- | Send a JSON-RPC notification. The server normally answers with 202 and no
-- body; a new session id is still captured if it appears.
postNotification
  :: Manager
  -> McpServerConfig
  -> Maybe McpSessionId
  -> Value
  -> IO (Either McpError (Maybe McpSessionId))
postNotification manager config session message = do
  raw <- postMcpRaw manager config session message
  pure (mcpHttpSession <$> raw)

postMcpRaw
  :: Manager
  -> McpServerConfig
  -> Maybe McpSessionId
  -> Value
  -> IO (Either McpError McpHttpReply)
postMcpRaw manager config session message = do
  outcome <- trySync (send manager)
  pure $ case outcome of
    Left failure -> Left (McpTransportError failure)
    Right value -> value
  where
    send currentManager = do
      initialRequest <- parseRequest (mcpServerUrl config)
      let request =
            initialRequest
              { method = "POST"
              , requestHeaders =
                  [ ("Content-Type", "application/json")
                  , ("Accept", "application/json, text/event-stream")
                  , ("MCP-Protocol-Version", BS8.pack mcpProtocolVersion)
                  ]
                    ++ sessionHeaders
              , requestBody = RequestBodyLBS (Aeson.encode message)
              , responseTimeout = responseTimeoutMicro mcpTimeoutMicros
              , redirectCount = 0
              , checkResponse = \_ _ -> pure ()
              }
      withResponse request currentManager $ \response -> do
        bodyResult <-
          timeout
            mcpBodyTimeoutMicros
            (readBodyAtMost maxMcpBody (brRead (responseBody response)))
        case bodyResult of
          Nothing -> pure (Left (McpTransportError "mcp: response body timed out"))
          Just body ->
            if statusCode (responseStatus response) >= 400
              then
                pure
                  ( Left
                      ( McpHttpError
                          (statusCode (responseStatus response))
                          (decodeUtf8Lenient (BS.take 1024 body))
                      )
                  )
              else
                pure
                  ( Right
                      McpHttpReply
                        { mcpHttpSession =
                            mcpSessionIdFromString . BS8.unpack
                              <$> lookup hMcpSessionId (responseHeaders response)
                        , mcpHttpContentType =
                            maybe "" BS8.unpack (lookup hContentType (responseHeaders response))
                        , mcpHttpBody = body
                        }
                  )

    sessionHeaders =
      case session of
        Nothing -> []
        Just value -> [("Mcp-Session-Id", BS8.pack (mcpSessionIdText value))]

-- | Decode either an SSE stream or a plain JSON response into JSON-RPC values.
responseValues :: McpHttpReply -> Either McpError [Value]
responseValues reply
  | "text/event-stream" `isInfixOf` mcpHttpContentType reply =
      traverse decodeValue (decodeSsePayloads (mcpHttpBody reply))
  | BS.null (mcpHttpBody reply) =
      protocolError "MCP response body is empty"
  | otherwise =
      (: []) <$> decodeValue (mcpHttpBody reply)
  where
    decodeValue bytes =
      case Aeson.decodeStrict' bytes of
        Just value -> Right value
        Nothing -> protocolError "MCP response is not valid JSON"

-- | MCP tool results can be large pages or search bundles. A complete JSON
-- document must fit, so this is larger than the web-tool body limit while still
-- bounding one call.
maxMcpBody :: Int
maxMcpBody = 16 * 1024 * 1024

mcpTimeoutMicros :: Int
mcpTimeoutMicros = 60 * 1000 * 1000

-- | A body that stops arriving is not covered by the header response timeout.
mcpBodyTimeoutMicros :: Int
mcpBodyTimeoutMicros = 60 * 1000 * 1000

hMcpSessionId :: HeaderName
hMcpSessionId = "Mcp-Session-Id"
