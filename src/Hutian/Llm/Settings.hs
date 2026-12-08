-- | Launcher settings for the model connection and session launch. Parsing is
-- pure so the shell can reject bad arguments before any IO or request happens.
module Hutian.Llm.Settings
  ( Api (..)
  , apiFor
  , LlmUrl (..)
  , ModelName (..)
  , SystemPrompt (..)
  , LlmSettings (..)
  , LaunchSettings (..)
  , maxShellTimeoutSeconds
  , parseLlmSettingsWithFiles
  , parseLlmLaunchWithFiles
  , llmFilePaths
  , urlPath
  ) where

import qualified Data.Aeson as Aeson
import Data.Char (isControl, isSpace)
import Data.List (isPrefixOf, isSuffixOf, nub)
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Text.Read (readMaybe)
import Hutian.Cli
  ( OptionKind (..)
  , OptionSpec (..)
  , appendUsage
  , hasOption
  , missingOptions
  , missingOptionsMessage
  , optionSpecPairs
  , optionSpecText
  , optionValueFor
  , optionValuesFor
  , parseOptionsWithPositionalsRepeatable
  , requiredOption
  , usageLine
  )
import Hutian.Policy (ToolPolicy (..), toolPolicyArgument, toolPolicyFromArgument)
import Hutian.Shell (defaultShellTimeoutSeconds)
import Hutian.Tool.Catalog (ToolCatalog, toolCatalog)
import Hutian.Tool.Config
  ( SubagentConfigs (..)
  , ToolConfig (..)
  , defaultToolConfig
  )
import Hutian.Tool.Namespace (validateToolConfig)
import Hutian.Tool.ResultText (defaultMaxToolResultBytes)
import Hutian.Verbosity (Verbosity (..), verbosityFromArgument)

-- | The longest accepted foreground-command timeout. Keeping seconds in a
-- small range prevents the microseconds conversion from overflowing and bounds
-- how long one tool call can hold a turn open.
maxShellTimeoutSeconds :: Int
maxShellTimeoutSeconds = 24 * 60 * 60

-- | Connection settings supplied by the launcher.
data LlmSettings = LlmSettings
  { settingUrl :: LlmUrl
  , settingModel :: ModelName
  , settingSystemPrompt :: SystemPrompt
  , settingSocket :: Maybe FilePath
  , settingVerbosity :: Verbosity
  -- | The model's tool policies, nested subagent configuration, and discovered
  -- MCP tools. Term mode is unaffected.
  , settingTools :: ToolCatalog
  }
  deriving stock (Eq, Show)

-- | Per-launch settings that are not part of the model connection.
data LaunchSettings = LaunchSettings
  { launchLlm :: LlmSettings
  , -- | Where to write the session transcript. The shell appends @.jsonl@ and
    -- @.md@ if the path has neither extension.
    launchTranscript :: Maybe FilePath
  , -- | The byte budget for one model-visible tool result.
    launchMaxToolResultBytes :: Int
  , -- | The limit for one foreground shell command, in seconds.
    launchShellTimeoutSeconds :: Int
  , -- | Image files to attach to the batch prompt, in command-line order.
    launchImagePaths :: [FilePath]
  }
  deriving stock (Eq, Show)

-- | Which llama.cpp endpoint the URL names. Derived from the URL wherever the
-- request shape is chosen, so the settings cannot hold a mismatched API.
data Api
  = ChatApi
  | CompletionApi
  deriving stock (Eq, Show)

-- | Classify an endpoint. A trailing slash is ignored so a proxy that appends
-- one does not silently switch to the completion API.
apiFor :: LlmUrl -> Api
apiFor url
  | "/v1/chat/completions" `isSuffixOf` dropTrailingSlash (urlPath url) = ChatApi
  | otherwise = CompletionApi
  where
    dropTrailingSlash path =
      case reverse path of
        '/' : rest -> reverse rest
        _ -> path

newtype LlmUrl = LlmUrl {unLlmUrl :: String}
  deriving stock (Eq, Show)

newtype ModelName = ModelName {unModelName :: String}
  deriving stock (Eq, Show)

newtype SystemPrompt = SystemPrompt {unSystemPrompt :: String}
  deriving stock (Eq, Show)

-- | Parse the launcher-provided connection settings. All three connection
-- options are required so the shell never falls back to ambient environment
-- variables. '--llama-socket' is optional and moves the HTTP request to the
-- host relay. '--model-shell' selects deny, ask, or allow for the model's shell
-- tool; its absence denies the tool, not the user's term mode.
--
-- Settings with already-loaded contents for the file-backed options are parsed
-- by 'parseLlmSettingsWithFiles'. 'Hutian.Llm.loadLlmLaunch' reads and removes
-- the files before calling it so the contents never appear in the process
-- listing.
parseLlmSettingsWithFiles :: [(FilePath, String)] -> [String] -> Either String LlmSettings
parseLlmSettingsWithFiles loaded arguments = do
  (launch, positionals) <- parseLlmLaunchWithFiles loaded arguments
  case positionals of
    [] ->
      case launchTranscript launch of
        Nothing -> Right (launchLlm launch)
        Just _ -> Left ("unknown argument: --transcript\n" ++ llmUsage)
    first : _ -> Left ("unknown argument: " ++ first ++ "\n" ++ llmUsage)

-- | Parse launch settings and return the positional arguments that follow them.
-- The launcher passes the first user message this way so batch mode needs no
-- interactive prompt.
parseLlmLaunchWithFiles
  :: [(FilePath, String)]
  -> [String]
  -> Either String (LaunchSettings, [String])
parseLlmLaunchWithFiles loaded arguments = do
  (options, positionals) <-
    appendUsage llmUsage (parseOptionsWithPositionalsRepeatable repeatableOptions llmOptionSpec arguments)
  let missingOption inline file =
        [inline | not (hasOption inline options || hasOption file options)]
      missing =
        missingOptions ["--llama-url", "--verbosity"] options
          ++ missingOption "--model" "--model-file"
          ++ missingOption "--system-prompt" "--system-prompt-file"
  launch <-
    case missing of
      [] -> do
        url <- required "--llama-url" options
        model <- valueOrFile "--model" "--model-file" options
        systemPrompt <- valueOrFile "--system-prompt" "--system-prompt-file" options
        verbosityValue <- required "--verbosity" options
        verbosity <-
          case verbosityFromArgument verbosityValue of
            Just value -> Right value
            Nothing ->
              Left
                ( "invalid value for --verbosity: "
                    ++ verbosityValue
                    ++ " (expected low, normal, or high)\n"
                    ++ llmUsage
                )
        tools <- toolsOption options
        settings <-
          settingsFrom
            (LlmUrl url)
            (ModelName model)
            (SystemPrompt systemPrompt)
            (optionValueFor "--llama-socket" options)
            verbosity
            tools
        transcript <- parseTranscriptOption options
        maxToolResultBytes <- parseMaxToolResultBytes options
        shellTimeoutSeconds <- parseShellTimeoutSeconds options
        let imagePaths = optionValuesFor "--image" options
        validateImageEndpoint settings imagePaths
        pure
          ( LaunchSettings
              settings
              transcript
              maxToolResultBytes
              shellTimeoutSeconds
              imagePaths
          )
      _ -> Left (missingOptionsMessage llmUsage missing)
  pure (launch, positionals)
  where
    required = requiredOption llmUsage

    parseTranscriptOption options =
      case optionValueFor "--transcript" options of
        Nothing -> Right Nothing
        Just path -> do
          validateNonEmpty "--transcript" path
          Right (Just path)

    parseMaxToolResultBytes =
      parsePositiveInt
        "--max-tool-result-bytes"
        defaultMaxToolResultBytes

    parseShellTimeoutSeconds options = do
      value <-
        parsePositiveInt
          "--shell-timeout-seconds"
          defaultShellTimeoutSeconds
          options
      if value > maxShellTimeoutSeconds
        then
          Left
            ( "invalid value for --shell-timeout-seconds: "
                ++ show value
                ++ " (expected a positive integer no greater than "
                ++ show maxShellTimeoutSeconds
                ++ ")\n"
                ++ llmUsage
            )
        else Right value

    parsePositiveInt option fallback options =
      case optionValueFor option options of
        Nothing -> Right fallback
        Just value ->
          case readMaybe value of
            Just number
              | number > 0 -> Right number
            _ ->
              Left
                ( "invalid value for "
                    ++ option
                    ++ ": "
                    ++ value
                    ++ " (expected a positive integer)\n"
                    ++ llmUsage
                )

    loadedContents flag path =
      case lookup path loaded of
        Just contents -> Right contents
        Nothing ->
          Left ("missing contents for " ++ flag ++ ": " ++ path ++ "\n" ++ llmUsage)

    valueOrFile inline file options =
      case (optionValueFor inline options, optionValueFor file options) of
        (Just value, Nothing) -> Right value
        (Nothing, Just path) -> loadedContents file path
        (Just _, Just _) ->
          Left ("use only one of " ++ inline ++ " and " ++ file ++ "\n" ++ llmUsage)
        (Nothing, Nothing) ->
          Left ("missing required argument: " ++ inline ++ " or " ++ file ++ "\n" ++ llmUsage)

    toolsOption options =
      case optionValueFor "--tools-file" options of
        Just path -> do
          contents <- loadedContents "--tools-file" path
          config <- decodeFile "--tools-file" path contents
          shell <- policyOption "--model-shell" (toolShell config) options
          webfetch <- policyOption "--model-webfetch" (toolWebfetch config) options
          image <- policyOption "--model-image" (toolImage config) options
          ensurePolicyMatches "--model-shell" (toolShell config) shell
          ensurePolicyMatches "--model-webfetch" (toolWebfetch config) webfetch
          ensurePolicyMatches "--model-image" (toolImage config) image
          case optionValueFor "--subagent-file" options of
            Just _ ->
              Left
                ( "--subagent-file cannot be combined with --tools-file\n"
                    ++ llmUsage
                )
            Nothing -> pure config
        Nothing -> do
          shell <- policyOption "--model-shell" ToolDeny options
          webfetch <- policyOption "--model-webfetch" ToolDeny options
          image <- policyOption "--model-image" ToolDeny options
          subagent <- subagentsOption options
          pure
            defaultToolConfig
              { toolShell = shell
              , toolWebfetch = webfetch
              , toolImage = image
              , toolSubagent = subagent
              }

    ensurePolicyMatches flag expected actual
      | expected == actual = Right ()
      | otherwise =
          Left
            ( "option "
                ++ flag
                ++ " = "
                ++ toolPolicyArgument actual
                ++ " conflicts with --tools-file, which sets "
                ++ toolPolicyArgument expected
                ++ "\n"
                ++ llmUsage
            )

    policyOption flag fallback options =
      case optionValueFor flag options of
        Nothing -> Right fallback
        Just value ->
          case toolPolicyFromArgument value of
            Just policy -> Right policy
            Nothing ->
              Left
                ( "invalid value for "
                    ++ flag
                    ++ ": "
                    ++ value
                    ++ " (expected deny, ask, or allow)\n"
                    ++ llmUsage
                )

    subagentsOption options =
      case optionValueFor "--subagent-file" options of
        Nothing -> Right []
        Just path -> do
          contents <- loadedContents "--subagent-file" path
          unSubagentConfigs <$> decodeFile "--subagent-file" path contents

decodeFile :: Aeson.FromJSON value => String -> FilePath -> String -> Either String value
decodeFile flag path contents =
  case Aeson.eitherDecodeStrict' (TextEncoding.encodeUtf8 (Text.pack contents)) of
    Right value -> Right value
    Left message -> Left (invalidFile flag path message)

invalidFile :: String -> FilePath -> String -> String
invalidFile flag path message =
  "invalid "
    ++ flag
    ++ " file "
    ++ path
    ++ ": "
    ++ message
    ++ "\n"
    ++ llmUsage

-- | File paths the caller must read before 'parseLlmSettingsWithFiles' or
-- 'parseLlmLaunchWithFiles'. The paths are deduplicated so a caller can point
-- both options at one file.
llmFilePaths :: [String] -> Either String [FilePath]
llmFilePaths arguments = do
  (options, _) <-
    appendUsage
      llmUsage
      (parseOptionsWithPositionalsRepeatable repeatableOptions llmOptionSpec arguments)
  pure . nub $
    catMaybes
      [ optionValueFor "--model-file" options
      , optionValueFor "--system-prompt-file" options
      , optionValueFor "--tools-file" options
      , optionValueFor "--subagent-file" options
      ]

llmOptionSpec :: [(String, OptionKind)]
llmOptionSpec = optionSpecPairs llmOptions

-- | The only option that may be supplied more than once.
repeatableOptions :: [String]
repeatableOptions = ["--image"]

llmOptions :: [OptionSpec]
llmOptions =
  [ llmUrlOption
  , verbosityOption
  , modelOption
  , modelFileOption
  , systemPromptOption
  , systemPromptFileOption
  , socketOption
  , toolsFileOption
  , modelShellOption
  , modelWebfetchOption
  , modelImageOption
  , subagentOption
  , transcriptOption
  , imageOption
  , maxToolResultOption
  , shellTimeoutOption
  ]

llmUrlOption, verbosityOption, modelOption, modelFileOption :: OptionSpec
llmUrlOption = OptionSpec "--llama-url" OptionValue "URL" False
verbosityOption = OptionSpec "--verbosity" OptionValue "low|normal|high" False
modelOption = OptionSpec "--model" OptionValue "MODEL" False
modelFileOption = OptionSpec "--model-file" OptionValue "PATH" False

systemPromptOption, systemPromptFileOption, socketOption, toolsFileOption :: OptionSpec
systemPromptOption = OptionSpec "--system-prompt" OptionValue "PROMPT" False
systemPromptFileOption = OptionSpec "--system-prompt-file" OptionValue "PATH" False
socketOption = OptionSpec "--llama-socket" OptionValue "PATH" True
toolsFileOption = OptionSpec "--tools-file" OptionValue "PATH" True

modelShellOption, modelWebfetchOption, modelImageOption, subagentOption, transcriptOption, imageOption, maxToolResultOption, shellTimeoutOption :: OptionSpec
modelShellOption = OptionSpec "--model-shell" OptionValue "deny|ask|allow" True
modelWebfetchOption = OptionSpec "--model-webfetch" OptionValue "deny|ask|allow" True
modelImageOption = OptionSpec "--model-image" OptionValue "deny|ask|allow" True
subagentOption = OptionSpec "--subagent-file" OptionValue "PATH" True
transcriptOption = OptionSpec "--transcript" OptionValue "PATH" True
imageOption = OptionSpec "--image" OptionValue "PATH" True
maxToolResultOption = OptionSpec "--max-tool-result-bytes" OptionValue "BYTES" True
shellTimeoutOption = OptionSpec "--shell-timeout-seconds" OptionValue "SECONDS" True

-- | Reject malformed URLs, empty model names, and empty socket paths; an empty
-- system prompt is allowed.
settingsFrom :: LlmUrl -> ModelName -> SystemPrompt -> Maybe FilePath -> Verbosity -> ToolConfig -> Either String LlmSettings
settingsFrom url model systemPrompt socket verbosity tools = do
  validateLlmUrl url
  validateNonEmpty "--model" (unModelName model)
  maybe (Right ()) (validateNonEmpty "--llama-socket") socket
  validateToolConfig tools
  pure (LlmSettings url model systemPrompt socket verbosity (toolCatalog tools))

validateNonEmpty :: String -> String -> Either String ()
validateNonEmpty name value
  | null value = Left ("empty value for " ++ name ++ "\n" ++ llmUsage)
  | otherwise = Right ()

-- | The native completion endpoint flattens messages to one string and cannot
-- carry image parts. Reject the combination before a turn can start.
validateImageEndpoint :: LlmSettings -> [FilePath] -> Either String ()
validateImageEndpoint settings images =
  case apiFor (settingUrl settings) of
    ChatApi -> Right ()
    CompletionApi
      | null images -> Right ()
      | otherwise ->
          Left
            ( "--image requires an OpenAI-compatible /v1/chat/completions endpoint\n"
                ++ llmUsage
            )

-- | A URL must use http or https, name a host, and, if it has a path, start
-- that path with a slash. Validation happens before any request is attempted.
validateLlmUrl :: LlmUrl -> Either String ()
validateLlmUrl (LlmUrl url)
  | null url = invalid "empty value for --llama-url"
  | any invalidChar url = invalid "invalid character in --llama-url"
  | otherwise =
      case stripScheme url of
        Nothing -> invalid "invalid value for --llama-url: expected an http:// or https:// URL"
        Just rest
          | null (authorityOf rest) ->
              invalid "invalid value for --llama-url: missing host"
          | not (null path) && take 1 path /= "/" ->
              invalid "invalid value for --llama-url: the path must start with /"
          | otherwise -> Right ()
  where
    invalid message = Left (message ++ "\n" ++ llmUsage)
    invalidChar character = isSpace character || isControl character
    path = urlPath (LlmUrl url)

stripScheme :: String -> Maybe String
stripScheme text
  | "http://" `isPrefixOf` text = Just (drop (length ("http://" :: String)) text)
  | "https://" `isPrefixOf` text = Just (drop (length ("https://" :: String)) text)
  | otherwise = Nothing

-- | The authority part of a URL after its scheme.
authorityOf :: String -> String
authorityOf = takeWhile (`notElem` ['/', '?', '#'])

-- | The path of a URL without its scheme, authority, query, or fragment. A
-- value without a scheme is treated as a path already.
urlPath :: LlmUrl -> String
urlPath (LlmUrl url) =
  let withoutScheme = fromMaybe url (stripScheme url)
   in takeWhile (`notElem` ['?', '#'])
        (dropWhile (`notElem` ['/', '?', '#']) withoutScheme)

llmUsage :: String
llmUsage =
  usageLine
    "hutian-shell"
    [ optionSpecText llmUrlOption
    , optionSpecText verbosityOption
    , "(" ++ optionSpecText modelOption ++ " | " ++ optionSpecText modelFileOption ++ ")"
    , "(" ++ optionSpecText systemPromptOption ++ " | " ++ optionSpecText systemPromptFileOption ++ ")"
    , "[--] [PROMPT...]"
    ]
    (filter optionSpecOptional llmOptions)
