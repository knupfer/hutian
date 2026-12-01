{-@ LIQUID "--no-termination" @-}

-- | Validation of the model-facing tool namespace. The model receives one flat
-- set of function names, so built-ins, subagents, and MCP server prefixes must
-- not collide after name sanitization. MCP tools are checked per server after
-- discovery; the server prefix reserved here guarantees that two servers cannot
-- collide for every tool.
module Hutian.Tool.Namespace
  ( validateToolConfig
  ) where

import Control.Monad (foldM_)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Hutian.Mcp.Protocol (mcpServerPrefix)
import Hutian.Tool (builtinToolNames, subagentToolName)
import Hutian.Tool.Config
  ( AgentConfig (..)
  , HandlerConfigs (..)
  , McpServerConfig (..)
  , SubagentConfig (..)
  , ToolConfig (..)
  )

-- | Validate the whole configuration tree, including every subagent and result
-- handler's own tools.
validateToolConfig :: ToolConfig -> Either String ()
validateToolConfig = validateTools "tools"

validateTools :: String -> ToolConfig -> Either String ()
validateTools label config = do
  validateFlat label config
  mapM_ validateSubagent (toolSubagent config)
  mapM_ validateServer (toolMcp config)
  where
    validateSubagent agent =
      validateTools
        (label ++ " -> subagent " ++ show (subagentName agent) ++ " tools")
        (agentTools (subagentAgent agent))

    validateServer server =
      mapM_
        (validateHandler server)
        (Map.toList (unHandlerConfigs (mcpHandlers server)))

    validateHandler server (toolName, agent) =
      validateTools
        ( label
            ++ " -> MCP "
            ++ show (mcpServerName server)
            ++ " handler "
            ++ show toolName
            ++ " tools"
        )
        (agentTools agent)

validateFlat :: String -> ToolConfig -> Either String ()
validateFlat label config = do
  mapM_ rejectMcpSubagent subagents
  foldM_ (claim label) Map.empty names
  validateServerPrefixes label serverPrefixes
  where
    -- Built-in names stay reserved even when their policy is deny. A later
    -- policy change must not turn a configured subagent into a shadow.
    names =
      [ (name, "built-in tool " ++ show name)
      | name <- builtinToolNames
      ]
        ++ subagents
    subagents =
      [ (subagentToolName agent, "subagent " ++ show (subagentName agent))
      | agent <- toolSubagent config
      ]
    serverPrefixes =
      [ ( mcpServerPrefix (mcpServerName server)
        , "MCP server " ++ show (mcpServerName server)
        )
      | server <- toolMcp config
      ]
    rejectMcpSubagent (name, owner)
      | "mcp__" `isPrefixOf` name =
          Left
            ( owner
                ++ " uses the reserved MCP name prefix \"mcp__\" as "
                ++ show name
                ++ " in "
                ++ label
            )
      | otherwise = Right ()

-- | A server's function names all start with its prefix. Two prefixes where one
-- is a prefix of the other can therefore produce the same function name from
-- different servers, even when the names themselves differ.
validateServerPrefixes :: String -> [(String, String)] -> Either String ()
validateServerPrefixes label = go []
  where
    go _ [] = Right ()
    go seen (current@(prefix, owner) : rest) =
      case firstOverlap current seen of
        Nothing -> go (current : seen) rest
        Just (otherPrefix, otherOwner) ->
          Left
            ( "tool namespace conflict in "
                ++ label
                ++ ": "
                ++ owner
                ++ " prefix "
                ++ show prefix
                ++ " overlaps "
                ++ otherOwner
                ++ " prefix "
                ++ show otherPrefix
            )
    firstOverlap (prefix, _) seen =
      case
        [ other
        | other@(otherPrefix, _) <- seen
        , prefix `isPrefixOf` otherPrefix || otherPrefix `isPrefixOf` prefix
        ] of
        first : _ -> Just first
        [] -> Nothing

claim :: String -> Map.Map String String -> (String, String) -> Either String (Map.Map String String)
claim label seen (name, owner) =
  case Map.lookup name seen of
    Nothing -> Right (Map.insert name owner seen)
    Just previous ->
      Left
        ( "tool namespace conflict in "
            ++ label
            ++ ": "
            ++ owner
            ++ " and "
            ++ previous
            ++ " both use model name "
            ++ show name
        )
