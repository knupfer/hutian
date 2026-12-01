{-# LANGUAGE OverloadedStrings #-}

-- | JSON schema builders shared by built-in and MCP tool definitions, so every
-- advertised function has the same shape.
module Hutian.Tool.Schema
  ( functionTool
  , integerProperty
  , stringProperty
  ) where

import Data.Aeson (Value, object, (.=))

-- | An OpenAI-compatible function tool definition.
functionTool :: String -> String -> Value -> Value
functionTool name description parameters =
  object
    [ "type" .= ("function" :: String)
    , "function" .=
        object
          [ "name" .= (name :: String)
          , "description" .= (description :: String)
          , "parameters" .= parameters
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
