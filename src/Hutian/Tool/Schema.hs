{-# LANGUAGE OverloadedStrings #-}

-- | JSON schema builders shared by built-in and MCP tool definitions, so every
-- advertised function has the same shape. The typed record lets callers adjust
-- a definition without walking nested 'Value' objects.
module Hutian.Tool.Schema
  ( FunctionTool (..)
  , functionTool
  , functionToolValue
  , integerProperty
  , stringProperty
  ) where

import Data.Aeson (Value, object, (.=))

-- | One OpenAI-compatible function tool before it is encoded for a request.
data FunctionTool = FunctionTool
  { functionToolName :: String
  , functionToolDescription :: String
  , functionToolParameters :: Value
  }
  deriving stock (Eq, Show)

functionTool :: String -> String -> Value -> FunctionTool
functionTool = FunctionTool

-- | Encode a function tool in the shape the model API expects.
functionToolValue :: FunctionTool -> Value
functionToolValue tool =
  object
    [ "type" .= ("function" :: String)
    , "function" .=
        object
          [ "name" .= functionToolName tool
          , "description" .= functionToolDescription tool
          , "parameters" .= functionToolParameters tool
          ]
    ]

stringProperty :: String -> Value
stringProperty description =
  object
    [ "type" .= ("string" :: String)
    , "description" .= (description :: String)
    ]

integerProperty :: String -> Value
integerProperty description =
  object
    [ "type" .= ("integer" :: String)
    , "description" .= (description :: String)
    ]
