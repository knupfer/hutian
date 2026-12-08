{-# LANGUAGE OverloadedStrings #-}

-- | Pure tool protocol for the model: the advertised tool schemas, decoding a
-- call into a typed action, and turning policy plus action into a plan. The
-- terminal loop in "Hutian.Tool.Exec" performs the IO that the plan asks for,
-- so policy decisions stay testable without a terminal or a shell.
module Hutian.Tool
  ( CommandMode (..)
  , BuiltinTool (..)
  , ToolRef (..)
  , ToolAction (..)
  , Approval (..)
  , ToolPlan (..)
  , ToolRun (..)
  , toolDefinitionsFor
  , toolDefinitionsText
  , builtinToolNames
  , planToolWith
  , resolveTool
  , subagentToolName
  ) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import Data.Aeson.KeyMap (KeyMap)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Result (..))
import Data.Char (isControl, isSpace)
import Data.List (isPrefixOf)
import Data.Maybe (listToMaybe)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Hutian.Conversation (ToolCall (..))
import Hutian.Json (jsonText)
import Hutian.Jobs
  ( JobId
  , LineCount
  , WaitSeconds
  , defaultJobOutputLines
  , defaultJobWaitSeconds
  , jobIdFromInt
  , lineCount
  , lineCountValue
  , maxJobOutputLines
  , maxJobWaitSeconds
  , waitSeconds
  , waitSecondsValue
  )
import Hutian.Mcp.Protocol (mcpFunctionTool, mcpToolFunctionName, sanitizeName)
import Hutian.Policy (ToolPolicy (..), toolPolicyAdvertised)
import Hutian.Tool.Catalog
  ( McpServer (..)
  , McpTool (..)
  , ToolCatalog
  , catalogMcp
  , catalogImage
  , catalogShell
  , catalogSubagents
  , catalogWebfetch
  , mcpServerHandlersOf
  , mcpServerNameOf
  , mcpServerPolicyOf
  )
import Hutian.Tool.Config
  ( HandlerConfigs
  , SubagentConfig (..)
  , agentDescription
  , handlerConfigFor
  )
import Hutian.Tool.Error (toolError)
import Hutian.Tool.Schema
  ( FunctionTool (..)
  , functionTool
  , functionToolValue
  , integerProperty
  , stringProperty
  )

-- | Whether a shell command should block the current turn or run as a job.
data CommandMode
  = Foreground
  | Background
  deriving stock (Eq, Show)

-- | The tools built into Hutian. MCP tools are resolved separately because
-- they only exist after discovery.
data BuiltinTool
  = BuiltinShell
  | BuiltinShellBackground
  | BuiltinJobs
  | BuiltinJobOutput
  | BuiltinJobKill
  | BuiltinWebfetch
  | BuiltinViewImage
  deriving stock (Eq, Show, Enum, Bounded)

-- | A resolved tool name. An MCP tool carries the server that advertised it and
-- a subagent carries its configuration, so planning never has to match names a
-- second time.
data ToolRef
  = BuiltinRef BuiltinTool
  | McpRef McpServer McpTool
  | SubagentRef SubagentConfig
  deriving stock (Eq, Show)

-- | What a tool call asks to do, after its arguments have been decoded.
data ToolAction
  = RunShell CommandMode String
  | ListJobs
  | ReadJobOutput JobId LineCount WaitSeconds
  | KillJob JobId
  | FetchUrl String
  | ViewImage String
  | RunSubagent SubagentConfig String
  | CallMcp McpServer McpTool Value
  deriving stock (Eq, Show)

-- | Whether the action runs immediately or needs the user's approval.
data Approval
  = RunNow
  | AskUser
  deriving stock (Eq, Show)

-- | What the caller should do with one requested tool call.
data ToolPlan
  = -- | Send the message back to the model without running anything.
    PlanRefuse String
  | -- | Run, or ask first, the decoded action.
    PlanExecute Approval ToolAction
  deriving stock (Eq, Show)

-- | Whether the turn can continue after a batch of tool calls. Kept in the pure
-- protocol module so the model loop does not depend on the terminal executor.
data ToolRun
  = ToolsCompleted
  | ToolsAborted
  deriving stock (Eq, Show)

-- | The tool definitions as the JSON array sent in a chat request body, or an
-- empty string when no tools are advertised so the block stays hidden.
toolDefinitionsText :: ToolCatalog -> String
toolDefinitionsText catalog =
  case toolDefinitionsFor catalog of
    [] -> ""
    definitions -> jsonText (Aeson.toJSON definitions)

-- | The tools advertised to the model. They stay together in one module so the
-- request body and the call planner cannot drift apart.
toolDefinitionsFor :: ToolCatalog -> [Value]
toolDefinitionsFor catalog = map functionToolValue definitions
  where
    definitions =
      shellTools
        ++ webfetchTools
        ++ imageTools
        ++ subagentDefinitions
        ++ mcpTools
    shellTools
      | toolPolicyAdvertised (catalogShell catalog) =
          [ commandTool "shell" shellDescription
          , commandTool "shell_background" backgroundDescription
          , jobsTool
          , jobOutputTool
          , jobKillTool
          ]
      | otherwise = []
    webfetchTools
      | toolPolicyAdvertised (catalogWebfetch catalog) = [webfetchTool]
      | otherwise = []
    imageTools
      | toolPolicyAdvertised (catalogImage catalog) = [viewImageTool]
      | otherwise = []
    subagentDefinitions = map subagentTool (catalogSubagents catalog)
    mcpTools = concatMap serverTools (catalogMcp catalog)
    serverTools server
      | toolPolicyAdvertised (mcpServerPolicyOf server) =
          [ appendHandlerDescription
              (mcpToolName tool)
              (mcpServerHandlersOf server)
              (mcpFunctionTool (mcpServerNameOf server) tool)
          | tool <- mcpServerTools server
          ]
      | otherwise = []

-- | Append the result handler's description to a tool definition. The extra
-- line tells the main model that the raw result is processed before it sees it.
appendHandlerDescription :: String -> HandlerConfigs -> FunctionTool -> FunctionTool
appendHandlerDescription toolName handlers definition =
  case handlerConfigFor toolName handlers of
    Nothing -> definition
    Just config ->
      definition
        { functionToolDescription =
            functionToolDescription definition ++ "\n" ++ agentDescription config
        }

shellDescription :: String
shellDescription =
  "Run a shell command with /bin/sh -c in the sandbox. "
    ++ "Use it to inspect files, run builds and tests, and modify the workspace. "
    ++ "Each command starts in the sandbox working directory in a fresh shell, "
    ++ "so cd and exported variables do not persist between calls; use absolute "
    ++ "paths or combine steps such as cd dir && cmd in one command. "
    ++ "A command that runs past the configured timeout is stopped; use "
    ++ "shell_background for long-running work. "
    ++ "A large result is trimmed and names a file with the retained output."

backgroundDescription :: String
backgroundDescription =
  "Start a shell command in the background with /bin/sh -c and return a job id "
    ++ "immediately. stdin is closed; stdout and stderr go to the job's log. "
    ++ "Use jobs to list jobs, job_output to read a log, and job_kill to stop a "
    ++ "job. The command runs in its own process group and in a fresh shell; it "
    ++ "keeps running until it exits or is stopped, and is stopped when the shell "
    ++ "exits. A job's lifetime tracks its shell, so a command that backgrounds "
    ++ "children and exits can leave them running until job_kill stops the group. "
    ++ "Use this for servers, watchers, and long builds that should not block the "
    ++ "turn."

jobsTool :: FunctionTool
jobsTool =
  functionTool
    "jobs"
    ( "List the background jobs started in this session, including status, pid, "
        ++ "and command. Finished jobs stay listed until the shell exits."
    )
    (object [ "type" .= ("object" :: String)])

jobOutputTool :: FunctionTool
jobOutputTool =
  functionTool
    "job_output"
    ( "Read the end of a background job's log. The optional lines argument "
        ++ "controls how many lines are returned; it defaults to "
        ++ show (lineCountValue defaultJobOutputLines)
        ++ " and is capped at "
        ++ show maxJobOutputLines
        ++ ". The optional wait_seconds argument waits up to that many seconds "
        ++ "for a running job to finish first, capped at "
        ++ show maxJobWaitSeconds
        ++ "."
    )
    ( object
        [ "type" .= ("object" :: String)
        , "properties" .=
            object
              [ "job_id" .= integerProperty "The background job id."
              , "lines" .= integerProperty "How many trailing lines to read."
              , "wait_seconds"
                  .= integerProperty "Seconds to wait for a running job before reading."
              ]
        , "required" .= ["job_id" :: String]
        ]
    )

jobKillTool :: FunctionTool
jobKillTool =
  functionTool
    "job_kill"
    ( "Stop a background job by sending SIGTERM to its process group, then "
        ++ "SIGKILL if it does not exit. A job whose shell already exited is "
        ++ "reported as finished, and any children left in its process group are "
        ++ "stopped too."
    )
    ( object
        [ "type" .= ("object" :: String)
        , "properties" .=
            object
              ["job_id" .= integerProperty "The background job id."]
        , "required" .= ["job_id" :: String]
        ]
    )

webfetchTool :: FunctionTool
webfetchTool =
  functionTool
    "webfetch"
    ( "Fetch an http or https URL and return its response body. "
        ++ "Use it to read documentation, issues, or pages the user points to. "
        ++ "The response is bounded and non-success statuses are reported in the "
        ++ "result. A large body is trimmed and names a file with the complete result."
    )
    ( object
        [ "type" .= ("object" :: String)
        , "properties" .=
            object
              ["url" .= stringProperty "The http or https URL to fetch."]
        , "required" .= ["url" :: String]
        ]
    )

viewImageTool :: FunctionTool
viewImageTool =
  functionTool
    "view_image"
    ( "Attach a local image file so a vision-capable model can inspect it. "
        ++ "The path is resolved inside the sandbox; use PNG, JPEG, GIF, or WebP. "
        ++ "Use this for screenshots, diagrams, and other visual artifacts."
    )
    ( object
        [ "type" .= ("object" :: String)
        , "properties" .=
            object
              ["path" .= stringProperty "Path to the image file, relative to the working directory or absolute."]
        , "required" .= ["path" :: String]
        ]
    )

subagentTool :: SubagentConfig -> FunctionTool
subagentTool agent =
  functionTool
    (subagentToolName agent)
    (agentDescription (subagentAgent agent))
    ( object
        [ "type" .= ("object" :: String)
        , "properties" .=
            object
              ["prompt" .= stringProperty "The task for this subagent."]
        , "required" .= ["prompt" :: String]
        ]
    )

-- | The model-facing name of one subagent. The configured name shares the tool
-- namespace, so it must not collide with a built-in or MCP tool name.
subagentToolName :: SubagentConfig -> String
subagentToolName = sanitizeName . subagentName

commandTool :: String -> String -> FunctionTool
commandTool name description =
  functionTool
    name
    description
    ( object
        [ "type" .= ("object" :: String)
        , "properties" .=
            object
              ["command" .= stringProperty "The shell command to run."]
        , "required" .= ["command" :: String]
        ]
    )

-- | Resolve a model tool name against the catalog. Unknown names return
-- 'Nothing'; MCP and subagent names are matched against their configured
-- catalogs.
resolveTool :: ToolCatalog -> String -> Maybe ToolRef
resolveTool catalog name =
  case builtinToolFromName name of
    Just tool -> Just (BuiltinRef tool)
    Nothing ->
      case findMcpTool (catalogMcp catalog) name of
        Just (server, tool) -> Just (McpRef server tool)
        Nothing -> SubagentRef <$> findSubagent (catalogSubagents catalog) name

builtinToolFromName :: String -> Maybe BuiltinTool
builtinToolFromName name =
  listToMaybe
    [ tool
    | tool <- [minBound .. maxBound]
    , builtinToolName tool == name
    ]

builtinToolName :: BuiltinTool -> String
builtinToolName BuiltinShell = "shell"
builtinToolName BuiltinShellBackground = "shell_background"
builtinToolName BuiltinJobs = "jobs"
builtinToolName BuiltinJobOutput = "job_output"
builtinToolName BuiltinJobKill = "job_kill"
builtinToolName BuiltinWebfetch = "webfetch"
builtinToolName BuiltinViewImage = "view_image"

-- | Every name reserved by a built-in tool. The names stay reserved even when a
-- policy disables the tool, so a later policy change cannot silently shadow a
-- configured subagent.
builtinToolNames :: [String]
builtinToolNames = map builtinToolName [minBound .. maxBound]

-- | Resolve whether a tool may run. A configured subagent is always allowed;
-- built-ins and MCP tools carry their configured policy. A denial keeps the
-- message the model sees, so planning does not need a total 'ToolPolicy' with
-- an unreachable denied branch.
data ToolAccess
  = ToolAllowed AllowedPolicy
  | ToolDenied String

-- | A policy that permits use. 'ToolDeny' is represented by 'ToolDenied'.
data AllowedPolicy
  = PolicyAsk
  | PolicyAllow
  deriving stock (Eq, Show)

accessFor :: ToolCatalog -> ToolRef -> ToolAccess
accessFor catalog (BuiltinRef tool) =
  accessWith (builtinPolicy catalog tool) (builtinDisabledText tool)
accessFor _ (SubagentRef _) = ToolAllowed PolicyAllow
accessFor _ (McpRef server _) =
  accessWith
    (mcpServerPolicyOf server)
    ("the MCP server " ++ mcpServerNameOf server ++ " is disabled")

accessWith :: ToolPolicy -> String -> ToolAccess
accessWith ToolDeny message = ToolDenied message
accessWith ToolAsk _ = ToolAllowed PolicyAsk
accessWith ToolAllow _ = ToolAllowed PolicyAllow

builtinPolicy :: ToolCatalog -> BuiltinTool -> ToolPolicy
builtinPolicy catalog tool =
  case tool of
    BuiltinWebfetch -> catalogWebfetch catalog
    BuiltinViewImage -> catalogImage catalog
    _ -> catalogShell catalog

builtinDisabledText :: BuiltinTool -> String
builtinDisabledText tool =
  case tool of
    BuiltinWebfetch -> "the model webfetch tool is disabled"
    BuiltinViewImage -> "the model view_image tool is disabled"
    _ -> "the model shell tools are disabled"

-- | Resolve every configured tool and the request into an action. Unknown
-- tools, malformed arguments, empty values, and a denied policy all become a
-- refusal message that is fed back to the model instead of reaching the tool.
-- The policy check comes first, so a denied tool cannot probe argument shapes.
planToolWith :: ToolCatalog -> ToolCall -> ToolPlan
planToolWith catalog call =
  case resolveTool catalog (toolCallName call) of
    Nothing -> PlanRefuse (toolError ("unknown tool: " ++ toolCallName call))
    Just ref ->
      case accessFor catalog ref of
        ToolDenied message -> PlanRefuse (toolError message)
        ToolAllowed policy ->
          case decodeToolAction ref call of
            Left message -> PlanRefuse (toolError message)
            Right action -> PlanExecute (approvalFor policy action) action

approvalFor :: AllowedPolicy -> ToolAction -> Approval
approvalFor PolicyAsk action
  | actionRequiresApproval action = AskUser
  | otherwise = RunNow
approvalFor PolicyAllow _ = RunNow

-- | Whether an interactive @ask@ policy should ask before this action. Keeping
-- this exhaustive prevents a newly added action from silently defaulting to the
-- automatic path.
actionRequiresApproval :: ToolAction -> Bool
actionRequiresApproval action =
  case action of
    RunShell {} -> True
    FetchUrl {} -> True
    ViewImage {} -> True
    KillJob {} -> True
    CallMcp {} -> True
    ListJobs -> False
    ReadJobOutput {} -> False
    RunSubagent {} -> False

decodeToolAction :: ToolRef -> ToolCall -> Either String ToolAction
decodeToolAction ref call =
  case ref of
    BuiltinRef tool ->
      case tool of
        BuiltinShell -> RunShell Foreground <$> nonEmptyShellCommand call
        BuiltinShellBackground -> RunShell Background <$> nonEmptyShellCommand call
        BuiltinJobs -> Right ListJobs
        BuiltinJobOutput -> do
          arguments <- argumentsObject call
          ReadJobOutput
            <$> jobIdFrom arguments
            <*> linesFrom arguments
            <*> waitSecondsFrom arguments
        BuiltinJobKill -> KillJob <$> (argumentsObject call >>= jobIdFrom)
        BuiltinWebfetch -> FetchUrl <$> (stringArgument "url" call >>= webUrl)
        BuiltinViewImage -> ViewImage <$> nonEmptyImagePath call
    SubagentRef agent -> do
      arguments <- argumentsObject call
      prompt <- stringFrom "prompt" arguments
      if all isSpace prompt
        then Left "the subagent prompt is empty"
        else Right (RunSubagent agent prompt)
    McpRef server tool -> CallMcp server tool <$> mcpArguments call

nonEmptyShellCommand :: ToolCall -> Either String String
nonEmptyShellCommand call = do
  command <- stringArgument "command" call
  if all isSpace command
    then Left "the shell command is empty"
    else Right command

nonEmptyImagePath :: ToolCall -> Either String String
nonEmptyImagePath call = do
  path <- stringArgument "path" call
  if all isSpace path
    then Left "the image path is empty"
    else Right path

findMcpTool :: [McpServer] -> String -> Maybe (McpServer, McpTool)
findMcpTool servers name =
  listToMaybe
    [ (server, tool)
    | server <- servers
    , tool <- mcpServerTools server
    , mcpToolFunctionName (mcpServerNameOf server) (mcpToolName tool) == name
    ]

findSubagent :: [SubagentConfig] -> String -> Maybe SubagentConfig
findSubagent agents name =
  listToMaybe
    [ agent
    | agent <- agents
    , subagentToolName agent == name
    ]

mcpArguments :: ToolCall -> Either String Value
mcpArguments call
  | all isSpace (toolCallArguments call) = Right (object [])
  | otherwise =
      case decodedArguments call of
        Just value@(Object _) -> Right value
        Just Null -> Right (object [])
        Just _ -> Left "the MCP tool arguments must be a JSON object"
        Nothing -> Left "the MCP tool arguments are not valid JSON"

-- | Reject non-http URLs and whitespace before the HTTP client sees them.
webUrl :: String -> Either String String
webUrl url
  | all isSpace url = Left "the URL is empty"
  | any isControl url || any isSpace url = Left "the URL contains whitespace or control characters"
  | "http://" `isPrefixOf` url = Right url
  | "https://" `isPrefixOf` url = Right url
  | otherwise = Left "only http and https URLs are supported"

stringArgument :: String -> ToolCall -> Either String String
stringArgument name call = argumentsObject call >>= stringFrom name

stringFrom :: String -> KeyMap Value -> Either String String
stringFrom name arguments =
  case KeyMap.lookup (AesonKey.fromText (Text.pack name)) arguments of
    Just (String value) -> Right (Text.unpack value)
    _ -> Left ("missing string argument: " ++ name)

decodedArguments :: ToolCall -> Maybe Value
decodedArguments call =
  Aeson.decodeStrict'
    (TextEncoding.encodeUtf8 (Text.pack (toolCallArguments call)))

argumentsObject :: ToolCall -> Either String (KeyMap Value)
argumentsObject call =
  case decodedArguments call of
    Just (Object arguments) -> Right arguments
    _ -> Left "tool arguments are not a JSON object"

jobIdFrom :: KeyMap Value -> Either String JobId
jobIdFrom arguments = do
  identifier <-
    requiredIntArgument
      "job_id"
      "job_id must be a positive integer"
      arguments
  case jobIdFromInt identifier of
    Just jobId -> Right jobId
    Nothing -> Left "job_id must be a positive integer"

linesFrom :: KeyMap Value -> Either String LineCount
linesFrom arguments =
  lineCount
    <$> optionalIntArgument
      "lines"
      (lineCountValue defaultJobOutputLines)
      arguments

waitSecondsFrom :: KeyMap Value -> Either String WaitSeconds
waitSecondsFrom arguments =
  waitSeconds
    <$> optionalIntArgument
      "wait_seconds"
      (waitSecondsValue defaultJobWaitSeconds)
      arguments

-- | Read a required integer argument. The failure message covers values that
-- are present but not integers, so callers can describe their domain.
requiredIntArgument :: String -> String -> KeyMap Value -> Either String Int
requiredIntArgument name invalidMessage arguments =
  case KeyMap.lookup (AesonKey.fromText (Text.pack name)) arguments of
    Nothing -> Left ("missing integer argument: " ++ name)
    Just value -> parseIntValue invalidMessage value

-- | Read an optional integer argument, falling back when it is absent.
optionalIntArgument :: String -> Int -> KeyMap Value -> Either String Int
optionalIntArgument name fallback arguments =
  case KeyMap.lookup (AesonKey.fromText (Text.pack name)) arguments of
    Nothing -> Right fallback
    Just value -> parseIntValue (name ++ " must be an integer") value

parseIntValue :: String -> Value -> Either String Int
parseIntValue invalidMessage value =
  case (Aeson.fromJSON value :: Result Int) of
    Success result -> Right result
    Error _ -> Left invalidMessage
