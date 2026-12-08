{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module McpSpec (tests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, bracket, catch, finally)
import Data.Aeson (object, (.=))
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (toLower)
import Data.Either (fromRight)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Hutian.Conversation
  ( ConversationEntry (..)
  , ToolCall (..)
  , emptyConversation
  )
import Hutian.Image (ImageAttachment (..))
import Hutian.Jobs.Runtime (withJobRuntime)
import Hutian.Json (jsonInt, jsonText, lookupField)
import Hutian.Mcp
  ( McpToolOutcome (..)
  , callMcpToolWithSessions
  , discoverMcpServers
  , lookupMcpSession
  )
import Hutian.Output (interactiveOutput, silentOutput)
import Hutian.Policy (ToolPolicy (..))
import Hutian.Tool (ToolRun (..))
import Hutian.Tool.Catalog
  ( McpServer (..)
  , mcpSessionIdFromString
  , McpTool (..)
  , toolCatalog
  , withMcpServers
  )
import Hutian.Tool.Config
  ( AgentConfig (..)
  , HandlerConfigs (..)
  , McpServerConfig (..)
  , ToolConfig (..)
  , defaultToolConfig
  )
import Hutian.Tool.Exec (ToolRuntime (..), runToolCallsWith)
import Hutian.Transcript.Recorder (closeTranscript, openTranscript)
import Hutian.Verbosity (Verbosity (VerbosityNormal))
import Network.Socket
  ( Family (AF_INET)
  , SockAddr (SockAddrInet)
  , Socket
  , SocketOption (ReuseAddr)
  , SocketType (Stream)
  , accept
  , bind
  , close
  , defaultProtocol
  , listen
  , setSocketOption
  , socket
  , socketPort
  , tupleToHostAddress
  )
import Network.Socket.ByteString (recv, sendAll)
import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit
import TestSupport
  ( stripAnsi
  , newTestMcpSessions
  , testToolRuntimeWith
  , withPseudoTerminalOutput
  , withTemporaryDirectory
  )
import Text.Read (readMaybe)

tests :: TestTree
tests =
  testGroup
    "mcp"
    [ testCase "discovery and tool calls use the Streamable HTTP protocol" $
        withMcpUpstream $ \port requests -> do
          let server =
                McpServerConfig
                  { mcpServerName = "demo"
                  , mcpServerUrl = "http://127.0.0.1:" ++ show port ++ "/mcp"
                  , mcpServerPolicy = ToolAllow
                  , mcpHandlers = HandlerConfigs Map.empty
                  }
              config = defaultToolConfig {toolMcp = [server]}
          logs <- newIORef []
          sessions <- newTestMcpSessions
          discovered <-
            discoverMcpServers
              sessions
              (\message -> modifyIORef' logs (message :))
              (toolMcp config)
          readIORef logs >>= (@?= [])
          case discovered of
            [discoveredServer] -> do
              lookupMcpSession sessions (mcpServerUrl server)
                >>= (@?= Just (mcpSessionIdFromString "test-session"))
              map mcpToolName (mcpServerTools discoveredServer) @?= ["search"]
              case mcpServerTools discoveredServer of
                searchTool : _ -> do
                  result <-
                    callMcpToolWithSessions
                      sessions
                      discoveredServer
                      searchTool
                      (object ["query" .= ("haskell" :: String)])
                  result @?= Right (McpToolSucceeded "Found results" [])
                [] -> assertFailure "discovery returned no tools"
            _ -> assertFailure "discovery did not return exactly one server"
          bodies <- reverse <$> readIORef requests
          length bodies @?= 4
          assertBool
            "the initialized notification was sent"
            (any (("notifications/initialized" `isInfixOf`) . BS8.unpack) bodies)
          assertBool
            "tools/list used the session id"
            ( any
                (\body -> "tools/list" `isInfixOf` BS8.unpack body && "Mcp-Session-Id: test-session" `isInfixOf` BS8.unpack body)
                bodies
            )
          assertBool
            "tools/call used the session id"
            ( any
                (\body -> "tools/call" `isInfixOf` BS8.unpack body && "Mcp-Session-Id: test-session" `isInfixOf` BS8.unpack body)
                bodies
            )
    , testCase "a failed initialized notification is reported" $
        withFailingInitializedUpstream $ \port _ -> do
          let server =
                McpServerConfig
                  { mcpServerName = "demo"
                  , mcpServerUrl = "http://127.0.0.1:" ++ show port ++ "/mcp"
                  , mcpServerPolicy = ToolAllow
                  , mcpHandlers = HandlerConfigs Map.empty
                  }
          logs <- newIORef []
          sessions <- newTestMcpSessions
          discovered <-
            discoverMcpServers
              sessions
              (\message -> modifyIORef' logs (message :))
              [server]
          discovered @?= [McpServer server []]
          messages <- readIORef logs
          assertBool
            "the initialization failure is reported"
            ( any
                (\message ->
                   "HTTP 500" `isInfixOf` message
                     && "initialized rejected" `isInfixOf` message
                )
                messages
            )
    , testCase "an expired MCP session is re-established and cached" $
        withExpiringMcpUpstream $ \port requests -> do
          let server =
                McpServerConfig
                  { mcpServerName = "demo"
                  , mcpServerUrl = "http://127.0.0.1:" ++ show port ++ "/mcp"
                  , mcpServerPolicy = ToolAllow
                  , mcpHandlers = HandlerConfigs Map.empty
                  }
          sessions <- newTestMcpSessions
          discovered <- discoverMcpServers sessions (\_ -> pure ()) [server]
          case discovered of
            [discoveredServer] ->
              case mcpServerTools discoveredServer of
                searchTool : _ -> do
                  let arguments = object ["query" .= ("haskell" :: String)]
                  callMcpToolWithSessions sessions discoveredServer searchTool arguments
                    >>= (@?= Right (McpToolSucceeded "Found results" []))
                  callMcpToolWithSessions sessions discoveredServer searchTool arguments
                    >>= (@?= Right (McpToolSucceeded "Found results" []))
                  bodies <- reverse <$> readIORef requests
                  let initializeBodies =
                        filter
                          ("\"method\":\"initialize\"" `isInfixOf`)
                          (map BS8.unpack bodies)
                      newSessionCalls =
                        filter
                          ( \body ->
                              "tools/call" `isInfixOf` body
                                && "Mcp-Session-Id: session-2" `isInfixOf` body
                          )
                          (map BS8.unpack bodies)
                  length initializeBodies @?= 2
                  length newSessionCalls @?= 2
                [] -> assertFailure "discovery returned no tools"
            _ -> assertFailure "discovery did not return exactly one server"
    , testCase "result handlers for unknown MCP tools are reported" $
        withMcpUpstream $ \port _ -> do
          let handler =
                AgentConfig
                  { agentModel = "unused"
                  , agentDescription = "unused"
                  , agentSystemPrompt = "unused"
                  , agentTools = defaultToolConfig
                  }
              server =
                McpServerConfig
                  { mcpServerName = "demo"
                  , mcpServerUrl = "http://127.0.0.1:" ++ show port ++ "/mcp"
                  , mcpServerPolicy = ToolAllow
                  , mcpHandlers = HandlerConfigs (Map.fromList [("missing", handler)])
                  }
          logs <- newIORef []
          sessions <- newTestMcpSessions
          servers <-
            discoverMcpServers
              sessions
              (\message -> modifyIORef' logs (message :))
              [server]
          messages <- readIORef logs
          assertBool
            "unknown result tool is reported with the known names"
            ( any
                (\message ->
                   "handlers.missing" `isInfixOf` message
                     && "no tool" `isInfixOf` message
                     && "known tools: \"search\"" `isInfixOf` message
                )
                messages
            )
          length servers @?= 1
    , testCase "a result handler replaces the MCP output label" $
        withMcpUpstream $ \port _ ->
          withTemporaryDirectory "hutian-mcp-result" $ \directory ->
            withJobRuntime directory directory $ \jobs -> do
              let handler =
                    AgentConfig
                      { agentModel = "unused"
                      , agentDescription = "unused"
                      , agentSystemPrompt = "unused"
                      , agentTools = defaultToolConfig
                      }
                  server =
                    McpServerConfig
                      { mcpServerName = "demo"
                      , mcpServerUrl = "http://127.0.0.1:" ++ show port ++ "/mcp"
                      , mcpServerPolicy = ToolAllow
                      , mcpHandlers = HandlerConfigs (Map.fromList [("search", handler)])
                      }
              sessions <- newTestMcpSessions
              discovered <- discoverMcpServers sessions (\_ -> pure ()) [server]
              received <- newIORef Nothing
              transcript <- openTranscript (directory </> "session")
              base <-
                testToolRuntimeWith
                  sessions
                  directory
                  jobs
                  (Just transcript)
                  interactiveOutput
              withPseudoTerminalOutput $ \readOutput -> do
                let runtime =
                      base
                        { toolRuntimeVerbosity = VerbosityNormal
                        , toolRuntimeHandler =
                            \_ _ _ _ _ raw -> do
                              writeIORef received (Just raw)
                              pure (Right "handled\n")
                        }
                    catalog =
                      withMcpServers discovered
                        (toolCatalog (defaultToolConfig {toolMcp = [server]}))
                (_, conversation) <-
                  runToolCallsWith
                    runtime
                    catalog
                    emptyConversation
                    [ToolCall "call-1" "mcp__demo__search" "{\"query\":\"haskell\"}"]
                output <- readOutput
                let plain = stripAnsi output
                assertBool
                  "the MCP call is shown"
                  ("mcp.demo.search" `isInfixOf` plain)
                assertBool
                  "the raw result has no output label of its own"
                  (not ("mcp.demo.search.output" `isInfixOf` plain))
                assertBool
                  "the raw result is not printed outside the handler"
                  (not ("Found results" `isInfixOf` plain))
                readIORef received >>= (@?= Just "Found results\n")
                conversation @?= [ToolResultEntry "call-1" "handled\n"]
              closeTranscript transcript
              jsonl <- readFile (directory </> "session.jsonl")
              assertBool
                "the handler result is recorded"
                ("\"type\":\"tool.result\"" `isInfixOf` jsonl)
              assertBool
                "the handler result keeps the dotted tool name"
                ("\"name\":\"mcp.demo.search\"" `isInfixOf` jsonl)
              assertBool
                "the handler result is successful"
                ("\"ok\":true" `isInfixOf` jsonl)
    , testCase "a result handler answer is capped and saved" $
        withMcpUpstream $ \port _ ->
          withTemporaryDirectory "hutian-mcp-handler-capped" $ \directory ->
            withJobRuntime directory directory $ \jobs -> do
              let handler =
                    AgentConfig
                      { agentModel = "unused"
                      , agentDescription = "unused"
                      , agentSystemPrompt = "unused"
                      , agentTools = defaultToolConfig
                      }
                  server =
                    McpServerConfig
                      { mcpServerName = "demo"
                      , mcpServerUrl = "http://127.0.0.1:" ++ show port ++ "/mcp"
                      , mcpServerPolicy = ToolAllow
                      , mcpHandlers = HandlerConfigs (Map.fromList [("search", handler)])
                      }
              sessions <- newTestMcpSessions
              discovered <- discoverMcpServers sessions (\_ -> pure ()) [server]
              base <- testToolRuntimeWith sessions directory jobs Nothing silentOutput
              let runtime =
                    base
                      { toolRuntimeMaxToolResultBytes = 128
                      , toolRuntimeHandler =
                          \_ _ _ _ _ _ -> pure (Right (replicate 400 'h'))
                      }
                  catalog =
                    withMcpServers discovered
                      (toolCatalog (defaultToolConfig {toolMcp = [server]}))
              (_, conversation) <-
                runToolCallsWith
                  runtime
                  catalog
                  emptyConversation
                  [ToolCall "call-1" "mcp__demo__search" "{\"query\":\"haskell\"}"]
              case conversation of
                [ToolResultEntry "call-1" text] -> do
                  assertBool
                    "the handler result carries a marker"
                    ("[output truncated:" `isInfixOf` text)
                  assertBool
                    "the marker names the complete output"
                    ("complete output: " `isInfixOf` text)
                other ->
                  assertFailure
                    ("unexpected result count: " ++ show (length other))
    , testCase "an MCP tool error bypasses its result handler" $
        withMcpUpstreamWithToolResult fakeToolErrorResult $ \port _ ->
          withTemporaryDirectory "hutian-mcp-error" $ \directory ->
            withJobRuntime directory directory $ \jobs -> do
              let handler =
                    AgentConfig
                      { agentModel = "unused"
                      , agentDescription = "unused"
                      , agentSystemPrompt = "unused"
                      , agentTools = defaultToolConfig
                      }
                  server =
                    McpServerConfig
                      { mcpServerName = "demo"
                      , mcpServerUrl = "http://127.0.0.1:" ++ show port ++ "/mcp"
                      , mcpServerPolicy = ToolAllow
                      , mcpHandlers = HandlerConfigs (Map.fromList [("search", handler)])
                      }
              sessions <- newTestMcpSessions
              discovered <- discoverMcpServers sessions (\_ -> pure ()) [server]
              handled <- newIORef False
              base <- testToolRuntimeWith sessions directory jobs Nothing silentOutput
              let runtime =
                    base
                      { toolRuntimeHandler =
                          \_ _ _ _ _ _ -> do
                            writeIORef handled True
                            pure (Right "handler ran")
                      }
                  catalog =
                    withMcpServers discovered
                      (toolCatalog (defaultToolConfig {toolMcp = [server]}))
              (status, conversation) <-
                runToolCallsWith
                  runtime
                  catalog
                  emptyConversation
                  [ToolCall "call-1" "mcp__demo__search" "{\"query\":\"haskell\"}"]
              status @?= ToolsCompleted
              readIORef handled >>= (@?= False)
              conversation @?= [ToolResultEntry "call-1" "MCP tool error: nope\n"]
    , testCase "MCP image content is attached to the conversation" $
        withMcpUpstreamWithToolResult fakeImageToolResult $ \port _ ->
          withTemporaryDirectory "hutian-mcp-image" $ \directory ->
            withJobRuntime directory directory $ \jobs -> do
              let server =
                    McpServerConfig
                      { mcpServerName = "demo"
                      , mcpServerUrl = "http://127.0.0.1:" ++ show port ++ "/mcp"
                      , mcpServerPolicy = ToolAllow
                      , mcpHandlers = HandlerConfigs Map.empty
                      }
              sessions <- newTestMcpSessions
              discovered <- discoverMcpServers sessions (\_ -> pure ()) [server]
              runtime <-
                testToolRuntimeWith sessions directory jobs Nothing silentOutput
              let catalog =
                    withMcpServers discovered
                      (toolCatalog (defaultToolConfig {toolMcp = [server]}))
              (status, conversation) <-
                runToolCallsWith
                  runtime
                  catalog
                  emptyConversation
                  [ToolCall "call-1" "mcp__demo__search" "{\"query\":\"haskell\"}"]
              status @?= ToolsCompleted
              case conversation of
                [ToolResultEntry "call-1" text, UserImagesEntry "" [image]] -> do
                  assertBool
                    "the tool result names the image"
                    ("[image attached" `isInfixOf` text)
                  imageAttachmentMime image @?= "image/png"
                other -> assertFailure ("unexpected conversation: " ++ show other)
    , testCase "MCP image content is omitted for completion endpoints" $
        withMcpUpstreamWithToolResult fakeImageToolResult $ \port _ ->
          withTemporaryDirectory "hutian-mcp-image-omitted" $ \directory ->
            withJobRuntime directory directory $ \jobs -> do
              let server =
                    McpServerConfig
                      { mcpServerName = "demo"
                      , mcpServerUrl = "http://127.0.0.1:" ++ show port ++ "/mcp"
                      , mcpServerPolicy = ToolAllow
                      , mcpHandlers = HandlerConfigs Map.empty
                      }
              sessions <- newTestMcpSessions
              discovered <- discoverMcpServers sessions (\_ -> pure ()) [server]
              base <-
                testToolRuntimeWith sessions directory jobs Nothing silentOutput
              let runtime = base {toolRuntimeImageSupport = False}
                  catalog =
                    withMcpServers discovered
                      (toolCatalog (defaultToolConfig {toolMcp = [server]}))
              (_, conversation) <-
                runToolCallsWith
                  runtime
                  catalog
                  emptyConversation
                  [ToolCall "call-1" "mcp__demo__search" "{\"query\":\"haskell\"}"]
              case conversation of
                [ToolResultEntry "call-1" text] ->
                  assertBool
                    "the result explains the omission"
                    ("[images omitted:" `isInfixOf` text)
                other -> assertFailure ("unexpected conversation: " ++ show other)
    , testCase "a denied MCP server is not contacted" $ do
        let server =
              McpServerConfig
                { mcpServerName = "denied"
                , mcpServerUrl = "http://127.0.0.1:1/mcp"
                , mcpServerPolicy = ToolDeny
                , mcpHandlers = HandlerConfigs Map.empty
                }
        logs <- newIORef []
        sessions <- newTestMcpSessions
        discovered <-
          discoverMcpServers
            sessions
            (\message -> modifyIORef' logs (message :))
            [server]
        discovered @?= [McpServer server []]
        readIORef logs >>= (@?= [])
    , testCase "same-turn MCP calls to one server run concurrently" $
        withConcurrentMcpUpstream $ \port requests maxActive -> do
          let server =
                McpServerConfig
                  { mcpServerName = "demo"
                  , mcpServerUrl = "http://127.0.0.1:" ++ show port ++ "/mcp"
                  , mcpServerPolicy = ToolAllow
                  , mcpHandlers = HandlerConfigs Map.empty
                  }
          sessions <- newTestMcpSessions
          discovered <- discoverMcpServers sessions (\_ -> pure ()) [server]
          case discovered of
            [_] -> do
              writeIORef maxActive 0
              withTemporaryDirectory "hutian-mcp-concurrent" $ \directory ->
                withJobRuntime directory directory $ \jobs -> do
                  runtime <-
                    testToolRuntimeWith sessions directory jobs Nothing silentOutput
                  let catalog =
                        withMcpServers
                          discovered
                          (toolCatalog (defaultToolConfig {toolMcp = [server]}))
                      call callId query =
                        ToolCall
                          callId
                          "mcp__demo__search"
                          (jsonText (object ["query" .= (query :: String)]))
                  (_, conversation) <-
                    runToolCallsWith
                      runtime
                      catalog
                      emptyConversation
                      [call "call-1" "one", call "call-2" "two"]
                  case conversation of
                    [ ToolResultEntry "call-1" first,
                      ToolResultEntry "call-2" second
                      ] ->
                        assertBool
                          "both results are returned in order"
                          ( "Found results" `isInfixOf` first
                              && "Found results" `isInfixOf` second
                          )
                    _ -> assertFailure "MCP concurrency test did not record both results"
              bodies <- readIORef requests
              let requestIds = reverse (mapMaybe requestIdOf bodies)
              length requestIds @?= 4
              assertBool
                "discovery and parallel calls use fresh JSON-RPC ids"
                (length (nub requestIds) == length requestIds)
            _ -> assertFailure "MCP discovery did not return one server"
          readIORef maxActive >>= (@?= 2)
    , testCase "MCP servers are discovered concurrently" $
        withConcurrentMcpUpstream $ \port _ maxActive -> do
          let config name =
                McpServerConfig
                  { mcpServerName = name
                  , mcpServerUrl = "http://127.0.0.1:" ++ show port ++ "/mcp"
                  , mcpServerPolicy = ToolAllow
                  , mcpHandlers = HandlerConfigs Map.empty
                  }
          writeIORef maxActive 0
          sessions <- newTestMcpSessions
          servers <-
            discoverMcpServers
              sessions
              (\_ -> pure ())
              [config "a", config "b"]
          map (mcpServerName . mcpServerConfig) servers
            @?= ["a", "b"]
          readIORef maxActive >>= (@?= 2)
    ]

-- * Fake MCP server

withMcpUpstream :: (Int -> IORef [ByteString] -> IO a) -> IO a
withMcpUpstream = withMcpUpstreamWithToolResult fakeToolCallResult

-- | Run a fake MCP server whose @tools/call@ result is the given JSON object.
-- Discovery and initialization still use the normal responses.
withMcpUpstreamWithToolResult :: ByteString -> (Int -> IORef [ByteString] -> IO a) -> IO a
withMcpUpstreamWithToolResult toolResult action =
  bracket start stop $ \(port, requests, _) -> action port requests
  where
    start = do
      listener <- socket AF_INET Stream defaultProtocol
      setSocketOption listener ReuseAddr 1
      bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
      listen listener 8
      port <- fromIntegral <$> socketPort listener
      requests <- newIORef []
      _ <-
        forkIO $
          serveMany listener requests (pure . responseForWith toolResult) 4
      pure (port, requests, listener)
    stop (_, _, listener) = close listener `catch` \(_ :: SomeException) -> pure ()

-- | A server that accepts initialization but rejects the initialized
-- notification, so startup discovery must report the failure.
withFailingInitializedUpstream :: (Int -> IORef [ByteString] -> IO a) -> IO a
withFailingInitializedUpstream action =
  bracket start stop $ \(port, requests, _) -> action port requests
  where
    start = do
      listener <- socket AF_INET Stream defaultProtocol
      setSocketOption listener ReuseAddr 1
      bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
      listen listener 8
      port <- fromIntegral <$> socketPort listener
      requests <- newIORef []
      _ <- forkIO $ serveMany listener requests respond 2
      pure (port, requests, listener)
    stop (_, _, listener) = close listener `catch` \(_ :: SomeException) -> pure ()
    respond request
      | "notifications/initialized" `BS.isInfixOf` request =
          pure (httpErrorResponse 500 "initialized rejected")
      | otherwise = pure (responseFor request)

httpErrorResponse :: Int -> ByteString -> ByteString
httpErrorResponse status message =
  BS.concat
    [ "HTTP/1.1 "
    , BS8.pack (show status)
    , " Error\r\nContent-Type: text/plain\r\nContent-Length: "
    , BS8.pack (show (BS.length message))
    , "\r\nConnection: close\r\n\r\n"
    , message
    ]

withExpiringMcpUpstream :: (Int -> IORef [ByteString] -> IO a) -> IO a
withExpiringMcpUpstream action =
  bracket start stop $ \(port, requests, _) -> action port requests
  where
    start = do
      listener <- socket AF_INET Stream defaultProtocol
      setSocketOption listener ReuseAddr 1
      bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
      listen listener 8
      port <- fromIntegral <$> socketPort listener
      requests <- newIORef []
      validSessions <- newIORef []
      nextSession <- newIORef 0
      let state = ExpiringMcpState validSessions nextSession
      _ <- forkIO $ serveMany listener requests (responseForExpiring state) 16
      pure (port, requests, listener)
    stop (_, _, listener) = close listener `catch` \(_ :: SomeException) -> pure ()

-- | An MCP server that handles each connection in its own thread and tracks
-- the maximum number of requests handled at once.
withConcurrentMcpUpstream :: (Int -> IORef [ByteString] -> IORef Int -> IO a) -> IO a
withConcurrentMcpUpstream action =
  bracket start stop $ \(port, requests, maxActive, _) ->
    action port requests maxActive
  where
    start = do
      listener <- socket AF_INET Stream defaultProtocol
      setSocketOption listener ReuseAddr 1
      bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
      listen listener 16
      port <- fromIntegral <$> socketPort listener
      requests <- newIORef []
      active <- newIORef 0
      maxActive <- newIORef 0
      _ <- forkIO $ serveManyConcurrent listener requests active maxActive
      pure (port, requests, maxActive, listener)
    stop (_, _, _, listener) = close listener `catch` \(_ :: SomeException) -> pure ()

serveManyConcurrent :: Socket -> IORef [ByteString] -> IORef Int -> IORef Int -> IO ()
serveManyConcurrent listener requests active maxActive = go
  where
    go =
      ( do
          (connection, _) <- accept listener
          _ <- forkIO $ handleConnection connection
          go
      )
        `catch` \(_ :: SomeException) -> pure ()
    handleConnection connection =
      ( do
          request <- readHttpRequest connection
          modifyIORef' requests (request :)
          response <- respond request
          sendAll connection response
      )
        `finally` (close connection `catch` \(_ :: SomeException) -> pure ())
    respond request
      | "tools/call" `BS.isInfixOf` request =
          withActive active maxActive (threadDelay 50000 >> pure (responseFor request))
      | "\"method\":\"initialize\"" `BS.isInfixOf` request =
          withActive active maxActive (threadDelay 50000 >> pure (responseFor request))
      | otherwise = pure (responseFor request)

withActive :: IORef Int -> IORef Int -> IO a -> IO a
withActive active maxActive action = do
  current <-
    atomicModifyIORef' active $ \count ->
      let next = count + 1 in (next, next)
  modifyIORef' maxActive (max current)
  action `finally` modifyIORef' active (subtract 1)

serveMany :: Socket -> IORef [ByteString] -> (ByteString -> IO ByteString) -> Int -> IO ()
serveMany listener requests respond = go
  where
    go 0 = pure ()
    go remaining =
      ( do
          (connection, _) <- accept listener
          request <- readHttpRequest connection
          modifyIORef' requests (request :)
          response <- respond request
          sendAll connection response
          close connection
          go (remaining - 1)
      )
        `catch` \(_ :: SomeException) -> pure ()

data ExpiringMcpState = ExpiringMcpState
  { expiringSessions :: IORef [String]
  , expiringNextSession :: IORef Int
  }

-- | The JSON-RPC id carried by a fake request. The real Streamable HTTP
-- transport routes a response to the request with this id, so the fake echoes
-- it instead of assuming every call uses id 1.
requestIdOf :: ByteString -> Maybe Int
requestIdOf request = do
  value <- Aeson.decodeStrict' (requestBodyOf request)
  identifier <-
    case value of
      Aeson.Object fields -> lookupField "id" fields
      _ -> Nothing
  jsonInt identifier

requestBodyOf :: ByteString -> ByteString
requestBodyOf request =
  let (_, rest) = BS8.breakSubstring "\r\n\r\n" request
   in BS.drop 4 rest

jsonRpcResult :: ByteString -> ByteString -> ByteString
jsonRpcResult request result =
  BS.concat
    [ "{\"jsonrpc\":\"2.0\",\"id\":"
    , BS8.pack (show (fromMaybe 1 (requestIdOf request)))
    , ",\"result\":"
    , result
    , "}"
    ]

fakeInitializeResult :: ByteString
fakeInitializeResult =
  "{\"protocolVersion\":\"2024-11-05\",\"capabilities\":{},\"serverInfo\":{\"name\":\"fake\",\"version\":\"1\"}}"

fakeToolsListResult :: ByteString
fakeToolsListResult =
  "{\"tools\":[{\"name\":\"search\",\"description\":\"Search.\",\"inputSchema\":{\"type\":\"object\",\"properties\":{\"query\":{\"type\":\"string\"}},\"required\":[\"query\"]}}]}"

fakeToolCallResult :: ByteString
fakeToolCallResult =
  "{\"content\":[{\"type\":\"text\",\"text\":\"Found results\"}]}"

fakeToolErrorResult :: ByteString
fakeToolErrorResult =
  "{\"isError\":true,\"content\":[{\"type\":\"text\",\"text\":\"nope\"}]}"

fakeImageToolResult :: ByteString
fakeImageToolResult =
  "{\"content\":[{\"type\":\"image\",\"data\":\"iVBORw0KGgo=\",\"mimeType\":\"image/png\"}]}"

responseForExpiring :: ExpiringMcpState -> ByteString -> IO ByteString
responseForExpiring state request
  | "notifications/initialized" `BS.isInfixOf` request =
      pure "HTTP/1.1 202 Accepted\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
  | "\"method\":\"initialize\"" `BS.isInfixOf` request = do
      number <-
        atomicModifyIORef'
          (expiringNextSession state)
          (\current -> (current + 1, current + 1))
      let session = "session-" ++ show number
      writeIORef (expiringSessions state) [session]
      pure
        ( sseResponseSession
            (Just (BS8.pack session))
            (jsonRpcResult request fakeInitializeResult)
        )
  | "\"method\":\"tools/list\"" `BS.isInfixOf` request = do
      valid <- requestHasValidSession state request
      if valid
        then do
          -- Discovery completes and the server then drops the session, as it
          -- would after the transport's idle timeout.
          writeIORef (expiringSessions state) []
          pure
            ( sseResponseSession
                Nothing
                (jsonRpcResult request fakeToolsListResult)
            )
        else pure notFoundResponse
  | "\"method\":\"tools/call\"" `BS.isInfixOf` request = do
      valid <- requestHasValidSession state request
      if valid
        then
          pure
            ( sseResponseSession
                Nothing
                (jsonRpcResult request fakeToolCallResult)
            )
        else pure notFoundResponse
  | otherwise = pure notFoundResponse

requestHasValidSession :: ExpiringMcpState -> ByteString -> IO Bool
requestHasValidSession state request = do
  sessions <- readIORef (expiringSessions state)
  pure
    ( any
        (\session -> ("Mcp-Session-Id: " <> BS8.pack session) `BS.isInfixOf` request)
        sessions
    )

notFoundResponse :: ByteString
notFoundResponse =
  let body = "Not Found: Session not found"
   in BS.concat
        [ "HTTP/1.1 404 Not Found\r\n"
        , "Content-Type: text/plain\r\n"
        , "Content-Length: "
        , BS8.pack (show (BS.length body))
        , "\r\nConnection: close\r\n\r\n"
        , body
        ]

responseFor :: ByteString -> ByteString
responseFor = responseForWith fakeToolCallResult

responseForWith :: ByteString -> ByteString -> ByteString
responseForWith toolResult request
  | "notifications/initialized" `BS.isInfixOf` request =
      "HTTP/1.1 202 Accepted\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
  | "initialize" `BS.isInfixOf` request =
      sseResponse
        True
        (jsonRpcResult request fakeInitializeResult)
  | "tools/list" `BS.isInfixOf` request =
      sseResponse
        False
        (jsonRpcResult request fakeToolsListResult)
  | "tools/call" `BS.isInfixOf` request =
      sseResponse
        False
        (jsonRpcResult request toolResult)
  | otherwise =
      "HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"

sseResponse :: Bool -> ByteString -> ByteString
sseResponse withSession =
  sseResponseSession
    (if withSession then Just "test-session" else Nothing)

sseResponseSession :: Maybe ByteString -> ByteString -> ByteString
sseResponseSession withSession payload =
  BS.concat
    [ "HTTP/1.1 200 OK\r\n"
    , "Content-Type: text/event-stream\r\n"
    , maybe "" (\session -> "Mcp-Session-Id: " <> session <> "\r\n") withSession
    , "Connection: close\r\n\r\n"
    , "data: \nid: 0\nretry: 3000\n\n"
    , "event: message\n"
    , "data: "
    , payload
    , "\n\n"
    ]

readHttpRequest :: Socket -> IO ByteString
readHttpRequest connection = do
  headResult <- recvUntil connection "\r\n\r\n" maxHead
  case headResult of
    Left _ -> pure BS.empty
    Right (rawHead, leftover) ->
      case contentLengthOf rawHead of
        Nothing -> pure rawHead
        Just bodyLength -> do
          bodyResult <- recvExactly connection bodyLength leftover
          pure (rawHead <> fromRight BS.empty bodyResult)

maxHead :: Int
maxHead = 64 * 1024

contentLengthOf :: ByteString -> Maybe Int
contentLengthOf rawHead =
  listToMaybe
    [ parsed
    | line <- BS8.lines rawHead
    , let (name, rest) = BS8.break (== ':') line
    , BS8.map toLower name == "content-length"
    , let value = BS8.dropWhile (== ' ') (BS8.drop 1 rest)
    , Just parsed <- [readMaybe (BS8.unpack value)]
    ]

-- Local minimal wire helpers; they mirror the ones used by the relay tests.
recvUntil :: Socket -> ByteString -> Int -> IO (Either String (ByteString, ByteString))
recvUntil connection marker limit = go BS.empty
  where
    go buffered
      | BS.length buffered > limit = pure (Left "marker limit exceeded")
      | otherwise = do
          chunk <- recvSome connection
          if BS.null chunk
            then pure (Left "connection closed before marker")
            else do
              let accumulated = buffered <> chunk
              case BS.breakSubstring marker accumulated of
                (before, remainder)
                  | BS.null remainder -> go accumulated
                  | otherwise -> pure (Right (before <> marker, BS.drop (BS.length marker) remainder))

recvExactly :: Socket -> Int -> ByteString -> IO (Either String ByteString)
recvExactly connection count buffered
  | BS.length buffered >= count = pure (Right (BS.take count buffered))
  | otherwise = do
      chunk <- recvSome connection
      if BS.null chunk
        then pure (Left "connection closed before body")
        else recvExactly connection count (buffered <> chunk)

recvSome :: Socket -> IO ByteString
recvSome connection = recv connection 32768
