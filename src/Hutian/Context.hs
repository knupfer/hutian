-- | Which agent turn is producing output, and where it sits in the agent path.
-- Kept in a small module so policy and verbosity code does not depend on the
-- ANSI rendering layer.
module Hutian.Context
  ( TurnContext (MainContext)
  , isSubagentContext
  , contextPath
  , subagentContext
  , pathPrefix
  , askLabel
  , sanitizeLabelText
  ) where

import Data.Char (isControl, isSpace)
import Data.List (dropWhileEnd, intercalate)

-- | A subagent carries its full path, outermost first. The main agent has an
-- empty path. Prompts use the path as a dotted prefix, for example
-- @foo.bar.think@. Only 'subagentContext' can build a nested context, so a
-- nameless subagent cannot be represented. Every path component is single-line
-- and control-free, so it is safe to place in a terminal label.
data TurnContext
  = MainContext
  | SubagentContext [String]
  deriving stock (Eq, Show)

isSubagentContext :: TurnContext -> Bool
isSubagentContext MainContext = False
isSubagentContext (SubagentContext _) = True

contextPath :: TurnContext -> [String]
contextPath MainContext = []
contextPath (SubagentContext path) = path

-- | Extend a context with one more subagent name. Control characters cannot
-- enter the path: they would otherwise let a configured or server-provided name
-- inject terminal escapes through every label built from the context.
subagentContext :: TurnContext -> String -> TurnContext
subagentContext parent name
  | null cleaned = parent
  | otherwise = SubagentContext (contextPath parent ++ [cleaned])
  where
    cleaned = trimLabel (sanitizeLabelText name)

-- | Make one line of configuration or server-provided text safe to place in a
-- prompt label. Control characters, including newlines and escape sequences,
-- become spaces; printable text is unchanged.
sanitizeLabelText :: String -> String
sanitizeLabelText = map replaceControl
  where
    replaceControl character
      | isControl character = ' '
      | otherwise = character

trimLabel :: String -> String
trimLabel = dropWhileEnd isSpace . dropWhile isSpace

-- | The prefix for a prompt run in this context. Empty for the main agent.
pathPrefix :: TurnContext -> String
pathPrefix context =
  case contextPath context of
    [] -> ""
    path -> intercalate "." path ++ "."

-- | The label for a model input prompt. The main agent's empty path yields
-- @ask@; a subagent @foo@ yields @foo.ask@.
askLabel :: TurnContext -> String
askLabel context = pathPrefix context ++ "ask"
