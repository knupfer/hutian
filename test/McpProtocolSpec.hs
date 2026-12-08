{-# LANGUAGE OverloadedStrings #-}

module McpProtocolSpec (tests) where

import Data.Aeson (object, (.=))
import qualified Data.ByteString.Char8 as BS8
import Data.List (isInfixOf)
import Hutian.Image (ImageAttachment (..))
import Hutian.Mcp.Protocol
import Hutian.Tool.Catalog (McpTool (..))
import Hutian.Tool.Schema (functionToolValue)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "mcp-protocol"
    [ testCase "tool names are namespaced for the API and displayed readably" $ do
        mcpToolFunctionName "demo" "search"
          @?= "mcp__demo__search"
        mcpToolDisplayName "demo" "search"
          @?= "mcp.demo.search"
        mcpToolFunctionName "a.b" "x y"
          @?= "mcp__a_b__x_y"
        mcpToolDisplayName "a.b" "x y"
          @?= "mcp.a.b.x y"
    , testCase "display names cannot carry terminal controls" $ do
        mcpToolDisplayName "demo\nserver" "search\ESC[2J"
          @?= "mcp.demo server.search [2J"
        mcpHandlerName "demo\nserver" "search\ESC[2J"
          @?= "mcp.demo server.search [2J.handler"
    , testCase "result handler paths use the real tool names" $ do
        mcpHandlerName "demo" "search"
          @?= "mcp.demo.search.handler"
        mcpHandlerName "a.b" "x y"
          @?= "mcp.a.b.x y.handler"
    , testCase "tools/list decodes descriptions and schemas" $
        parseTools
          ( object
              [ "tools"
                  .= [ object
                        [ "name" .= ("search" :: String)
                        , "description" .= ("Search the web." :: String)
                        , "inputSchema"
                            .= object
                              [ "type" .= ("object" :: String)
                              , "properties"
                                  .= object ["query" .= object ["type" .= ("string" :: String)]]
                              ]
                        ]
                     , object ["name" .= ("fetch" :: String)]
                     ]
              ]
          )
          @?= Right
            [ McpTool
                { mcpToolName = "search"
                , mcpToolDescription = "Search the web."
                , mcpToolInputSchema =
                    object
                      [ "type" .= ("object" :: String)
                      , "properties"
                          .= object ["query" .= object ["type" .= ("string" :: String)]]
                      ]
                }
            , McpTool
                { mcpToolName = "fetch"
                , mcpToolDescription = ""
                , mcpToolInputSchema = object ["type" .= ("object" :: String)]
                }
            ]
    , testCase "malformed tools are rejected" $ do
        parseTools (object ["tools" .= [object []]])
          @?= Left (McpProtocolError "MCP tool is missing a name")
        parseTools (object ["tools" .= [object ["name" .= ("" :: String)]]])
          @?= Left (McpProtocolError "MCP tool name is empty")
        parseTools (object [])
          @?= Left (McpProtocolError "MCP tools/list result is missing tools")
    , testCase "a JSON-RPC error becomes a readable message" $
        selectJsonRpcResponse
          7
          [ object
              [ "jsonrpc" .= ("2.0" :: String)
              , "id" .= (7 :: Int)
              , "error" .= object ["code" .= (-32602 :: Int), "message" .= ("bad params" :: String)]
              ]
          ]
          @?= Left (McpProtocolError "MCP error: bad params")
    , testCase "responses are selected by id" $
        selectJsonRpcResponse
          2
          [ object ["jsonrpc" .= ("2.0" :: String), "id" .= (1 :: Int), "result" .= object []]
          , object ["jsonrpc" .= ("2.0" :: String), "id" .= (2 :: Int), "result" .= object ["ok" .= True]]
          ]
          @?= Right (object ["ok" .= True])
    , testCase "string response ids are accepted" $
        selectJsonRpcResponse
          3
          [object ["jsonrpc" .= ("2.0" :: String), "id" .= ("3" :: String), "result" .= object ["ok" .= True]]]
          @?= Right (object ["ok" .= True])
    , testCase "text and error content become typed tool outcomes" $ do
        mcpToolOutcome
          (object ["content" .= [object ["type" .= ("text" :: String), "text" .= ("hello" :: String)]]])
          @?= Right (McpToolSucceeded "hello" [])
        mcpToolOutcome
          ( object
              [ "isError" .= True
              , "content" .= [object ["type" .= ("text" :: String), "text" .= ("nope" :: String)]]
              ]
          )
          @?= Right (McpToolFailed "MCP tool error: nope" [])
    , testCase "image content is decoded into an attachment" $
        case
            mcpToolOutcome
              ( object
                  [ "content"
                      .= [ object
                            [ "type" .= ("image" :: String)
                            , "data" .= ("iVBORw0KGgo=" :: String)
                            , "mimeType" .= ("image/png" :: String)
                            ]
                         ]
                  ]
              )
          of
            Right (McpToolSucceeded text [image]) -> do
              assertBool "expected an attachment marker" ("[image attached" `isInfixOf` text)
              imageAttachmentMime image @?= "image/png"
            other -> assertFailure ("unexpected outcome: " ++ show other)
    , testCase "structured content is returned as JSON text" $
        mcpToolOutcome
          (object ["structuredContent" .= object ["answer" .= (42 :: Int)]])
          @?= Right (McpToolSucceeded "{\"answer\":42}" [])
    , testCase "typed errors format consistently" $ do
        mcpErrorText (McpHttpError 502 "bad gateway")
          @?= "HTTP 502: bad gateway"
        mcpErrorText (McpHttpError 500 "")
          @?= "HTTP 500"
        mcpErrorText (McpTransportError "connection closed")
          @?= "connection closed"
    , testCase "SSE data payloads are extracted in order" $
        decodeSsePayloads
          ( BS8.pack
              "event: message\ndata: one\n\nevent: message\ndata: two\ndata: three\n\n"
          )
          @?= [BS8.pack "one", BS8.pack "two\nthree"]
    , testCase "empty SSE keep-alive events are ignored" $
        decodeSsePayloads
          ( BS8.pack
              "data: \nid: 0\nretry: 3000\n\ndata: {\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}\n\n"
          )
          @?= [BS8.pack "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}"]
    , testCase "the tool definition carries the description" $
        functionToolValue
          ( mcpFunctionTool
              "demo"
              McpTool
                { mcpToolName = "search"
                , mcpToolDescription = "Search the web."
                , mcpToolInputSchema = object ["type" .= ("object" :: String)]
                }
          )
          @?= object
            [ "type" .= ("function" :: String)
            , "function"
                .= object
                  [ "name" .= ("mcp__demo__search" :: String)
                  , "description" .= ("Search the web." :: String)
                  , "parameters" .= object ["type" .= ("object" :: String)]
                  ]
            ]
    ]
