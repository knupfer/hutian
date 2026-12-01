-- | The text that marks a tool result as a failure. Every place that reports a
-- failed tool call goes through this function, because the prefix is part of the
-- protocol the model reads back.
module Hutian.Tool.Error
  ( toolError
  ) where

toolError :: String -> String
toolError message = "tool error: " ++ message
