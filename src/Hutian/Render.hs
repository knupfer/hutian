-- | Pure ANSI rendering for prompts, output labels, and terminal chrome.
--
-- Rendering is expressed as data and strings only. The single IO boundary that
-- writes these strings lives in "Hutian.Console".
module Hutian.Render
  ( PromptKind (LlmPrompt, ShellPrompt, ToolPrompt, SubagentPrompt)
  , OutputKind (..)
  , TurnContext
  , promptRenderText
  , toolPromptTextIn
  , toolTextPromptTextIn
  , subagentPromptText
  , toolLabelTextIn
  , prefixFor
  , reasoningLabelText
  , answerLabelText
  , systemPromptText
  , toolsPromptText
  , outputForegroundIn
  , outputBlockLabelTextIn
  , outputLabelTextIn
  , grayOutputText
  , grayOutputBytes
  , trailingNewline
  , trailingNewlineBytes
  , ToolApproval (..)
  , approvalForKey
  , approvalDecisionText
  , approvePromptText
  , moveCursorText
  , startPromptText
  , grayForeground
  , boldVibrantPink
  , boldTeal
  , boldRed
  , dimTealForeground
  , dimBlueForeground
  , CursorStyle (..)
  , cursorStyleText
  , pushCursorStyle
  , popCursorStyle
  , hideCursorText
  , showCursorText
  , resetCursorText
  , reset
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (toUpper)
import Data.List (isSuffixOf, zip4)
import Numeric (showHex)
import qualified Hutian.Ansi as Ansi
import Hutian.Context (TurnContext, isSubagentContext, pathPrefix)
import Hutian.Editor
  ( Prompt
  , cursorPosition
  , initialPrompt
  , physicalRows
  , prefixCharacterCounts
  , renderedLines
  , setPromptText
  , suggestionRowCount
  )
import Hutian.Markdown (renderMarkdownRowsWrapped)
import Hutian.Highlight (highlightJsonText, highlightShellLine)
import Hutian.Width (displayWidth)
import System.Console.ANSI
  ( clearFromCursorToScreenEndCode
  , cursorDownCode
  , cursorForwardCode
  , cursorUpCode
  , hideCursorCode
  , showCursorCode
  )

-- | What is being rendered above an input or command. User LLM prompts are
-- Markdown; user term input and model commands are shell text. Model commands
-- carry their tool name so the label cannot drift from the call.
data PromptKind
  = LlmPrompt
  | ShellPrompt
  | ToolPrompt TurnContext String
  | SubagentPrompt String
  deriving stock (Eq, Show)

-- | Which label and palette to use for captured output.
data OutputKind
  = TermOutput
  | ToolOutput
  deriving stock (Eq, Show)

-- | Render a prompt and return the text to write plus the cursor position.
promptRenderText :: PromptKind -> Int -> Int -> Prompt -> (String, (Int, Int))
promptRenderText kind previousRow width prompt =
  ( moveUp
      ++ "\r"
      ++ reset
      ++ renderRows (zip4 [0 :: Int ..] rows prefixCounts plainRows)
      ++ moveDown
      ++ "\r"
      ++ moveRight
  , (cursorRow, cursorColumn)
  )
  where
    prefix = prefixFor kind
    width' = max 1 width
    plainRows = physicalRows width prefix prompt
    (cursorRow, cursorColumn) = cursorPosition width prefix prompt
    total = length plainRows
    suggestionCount = suggestionRowCount width prompt
    inputRowCount = total - suggestionCount
    markdownRows = kind == LlmPrompt
    plainTextRows =
      case kind of
        LlmPrompt -> True
        SubagentPrompt _ -> True
        _ -> False
    rows
      | markdownRows =
          let styledRows =
                renderMarkdownRowsWrapped width' (renderedLines prefix prompt)
           in take inputRowCount (styledRows ++ repeat "")
                ++ drop inputRowCount plainRows
      | otherwise = plainRows
    prefixCounts = prefixCharacterCounts width prefix plainRows
    moveUp = cursorUpCode previousRow
    moveDown
      | cursorRow < total - 1 = cursorUpCode (total - 1 - cursorRow)
      | otherwise = ""
    moveRight = cursorForwardCode cursorColumn
    -- Clear below before the last row is drawn. Clearing after a full-width
    -- last row would start on the last cell, with a pending wrap, and erase
    -- the final character.
    renderRows [] = ""
    renderRows [row] = clearToEnd ++ renderRow row
    renderRows (row : rest) = renderRow row ++ renderRows rest
    renderRow (index, row, prefixCount, plainRow) =
      let (prefixPart, rest) = splitAt prefixCount row
          prefixOutput
            | prefixCount > 0 = prefixForegroundFor kind ++ prefixPart ++ reset
            | otherwise = ""
          restRendered
            | plainTextRows = dimPlainRow rest
            | index < inputRowCount = inputRow rest
            | otherwise = rest
          dimPlainRow text =
            case kind of
              SubagentPrompt _ -> grayForeground ++ text ++ reset
              _ -> text
          inputRow text =
            case kind of
              ToolPrompt _ _ -> grayForeground ++ text ++ reset
              _ -> highlightShellLine text
          styleReset
            | '\ESC' `elem` restRendered = reset
            | otherwise = ""
          clear
            | displayWidth plainRow >= width' = ""
            | otherwise = clearLine
          newline
            | index < total - 1 = "\n"
            | otherwise = ""
       in prefixOutput ++ restRendered ++ styleReset ++ clear ++ newline

-- | Render a command requested by the model as a dimmed prompt line, followed
-- by a newline. Only user prompts and the top-level answer are not dimmed.
toolPromptTextIn :: TurnContext -> String -> Int -> String -> String
toolPromptTextIn context toolName width command =
  fst (promptRenderText (ToolPrompt context toolName) 0 width (setPromptText command initialPrompt))
    ++ reset
    ++ "\n"

-- | Render a tool call whose argument is data rather than shell input. JSON
-- arguments are syntax-highlighted with a dim Skylighting style.
toolTextPromptTextIn :: TurnContext -> String -> Int -> String -> String
toolTextPromptTextIn context toolName _width text =
  toolPromptForeground context
    ++ pathPrefix context
    ++ toolName
    ++ reset
    ++ "\n"
    ++ highlightJsonText text
    ++ reset
    ++ "\n"

-- | A label for a tool call that has no command to show.
toolLabelTextIn :: TurnContext -> String -> String
toolLabelTextIn context toolName =
  toolPromptForeground context ++ pathPrefix context ++ toolName ++ reset

-- | Announce the subagent and the task prompt it was given. The label is the
-- full dotted path.
subagentPromptText :: String -> Int -> String -> String
subagentPromptText label width prompt =
  fst (promptRenderText (SubagentPrompt label) 0 width (setPromptText prompt initialPrompt))
    ++ reset
    ++ "\n"

-- | The prefix shown above a prompt. Every prompt label occupies its own line.
prefixFor :: PromptKind -> String
prefixFor LlmPrompt = "ask\n"
prefixFor ShellPrompt = "shell\n"
prefixFor (ToolPrompt context toolName) = pathPrefix context ++ toolName ++ "\n"
prefixFor (SubagentPrompt label) = label ++ "\n"

prefixForegroundFor :: PromptKind -> String
prefixForegroundFor (ToolPrompt context _) = toolPromptForeground context
prefixForegroundFor (SubagentPrompt _) = dimBlueForeground
prefixForegroundFor _ = boldVibrantPink

toolPromptForeground :: TurnContext -> String
toolPromptForeground = dimForegroundFor

-- | Dim foreground shared by reasoning, request blocks, and tool output: teal
-- for the main agent and blue for a subagent.
dimForegroundFor :: TurnContext -> String
dimForegroundFor context
  | isSubagentContext context = dimBlueForeground
  | otherwise = dimTealForeground

-- | The label above streamed reasoning. A subagent's reasoning uses its blue
-- so the nested turn stays visually distinct from the main model.
reasoningLabelText :: TurnContext -> String
reasoningLabelText context =
  dimForegroundFor context ++ pathPrefix context ++ "think" ++ reset

-- | The label above a streamed final answer.
answerLabelText :: TurnContext -> String
answerLabelText context =
  answerForeground context ++ pathPrefix context ++ "answer" ++ reset

answerForeground :: TurnContext -> String
answerForeground context
  | isSubagentContext context = dimBlueForeground
  | otherwise = boldTeal

-- | A full system message shown in high verbosity. The label matches the turn
-- palette and the body is dimmed, while the text itself is unchanged.
systemPromptText :: TurnContext -> String -> String
systemPromptText = requestBlockText "system"

-- | The tool definitions sent with the request, shown in high verbosity right
-- after the system block. The body is the exact JSON, highlighted like MCP
-- tool arguments.
toolsPromptText :: TurnContext -> String -> String
toolsPromptText _ "" = ""
toolsPromptText context text =
  requestLabel "tools" context
    ++ "\n"
    ++ highlightJsonText text
    ++ reset
    ++ newline
  where
    newline
      | "\n" `isSuffixOf` text = ""
      | otherwise = "\n"

requestBlockText :: String -> TurnContext -> String -> String
requestBlockText _ _ "" = ""
requestBlockText kind context text =
  requestLabel kind context
    ++ "\n"
    ++ grayForeground
    ++ text
    ++ reset
    ++ newline
  where
    newline
      | "\n" `isSuffixOf` text = ""
      | otherwise = "\n"

requestLabel :: String -> TurnContext -> String
requestLabel kind context =
  dimForegroundFor context
    ++ pathPrefix context
    ++ kind
    ++ reset

-- | The user's decision about a model-requested command. Only an explicit
-- @y@ or @n@ decides; @Ctrl+C@ aborts the whole LLM turn.
data ToolApproval
  = ToolApproved
  | ToolDenied
  | ToolAborted
  deriving stock (Eq, Show)

-- | Map a raw terminal key to an approval decision. Unrecognised keys are
-- ignored so a stray key cannot approve a command.
approvalForKey :: Char -> Maybe ToolApproval
approvalForKey 'y' = Just ToolApproved
approvalForKey 'Y' = Just ToolApproved
approvalForKey 'n' = Just ToolDenied
approvalForKey 'N' = Just ToolDenied
approvalForKey '\ETX' = Just ToolAborted
approvalForKey _ = Nothing

-- | The approval prompt shown while waiting for a key. The label uses the
-- user's prompt colour; the choices stay in the terminal's default colour.
approvePromptText :: String
approvePromptText =
  boldVibrantPink
    ++ "approve"
    ++ reset
    ++ "\n[y] Yes\n[n] No\n"

-- | Replace the two option lines with the chosen result. The cursor is assumed
-- to sit on the line after @[n] No@.
approvalDecisionText :: String -> String
approvalDecisionText decision =
  cursorUpCode 2 ++ "\r" ++ clearToEnd ++ decision ++ "\n"

-- | Render the sequence that moves from one cursor position to another.
moveCursorText :: (Int, Int) -> (Int, Int) -> String
moveCursorText (oldRow, _) (newRow, newColumn) =
  up ++ down ++ "\r" ++ right
  where
    up
      | newRow < oldRow = cursorUpCode (oldRow - newRow)
      | otherwise = ""
    down
      | newRow > oldRow = cursorDownCode (newRow - oldRow)
      | otherwise = ""
    right = cursorForwardCode newColumn

-- | Clear the line before the first prompt frame is drawn.
startPromptText :: String
startPromptText = clearLine

-- | Foreground for the label printed before command output. The colour is the
-- command's mode colour, dimmed like a thinking block; subagent tool output
-- uses the dimmed blue.
outputForegroundIn :: TurnContext -> OutputKind -> String
outputForegroundIn _ TermOutput = dimPinkForeground
outputForegroundIn context ToolOutput = dimForegroundFor context

-- | The label printed above captured output. The tool path makes the label
-- match the input prompt that caused the output.
outputLabelTextIn :: TurnContext -> String -> OutputKind -> String
outputLabelTextIn context toolPath kind =
  outputBlockLabelTextIn context kind (pathPrefix context ++ toolPath ++ ".output")

-- | An output-style label for arbitrary text.
outputBlockLabelTextIn :: TurnContext -> OutputKind -> String -> String
outputBlockLabelTextIn context kind label =
  outputForegroundIn context kind ++ label ++ reset

-- | Wrap captured output in gray when it is going to a terminal.
grayOutputText :: Bool -> String -> String
grayOutputText interactive text
  | interactive && not (null text) = grayForeground ++ text ++ reset
  | otherwise = text

-- | Byte-level 'grayOutputText'. Captured shell output is sanitized and
-- written as bytes, so a multi-megabyte result never becomes a 'String' just
-- to be encoded again.
grayOutputBytes :: Bool -> BS.ByteString -> BS.ByteString
grayOutputBytes interactive bytes
  | interactive && not (BS.null bytes) =
      BS8.pack grayForeground <> bytes <> BS8.pack reset
  | otherwise = bytes

-- | Terminate non-empty output with a newline, so a following label, prompt,
-- or the other output stream starts on its own line.
trailingNewline :: String -> String
trailingNewline [] = []
trailingNewline text
  | "\n" `isSuffixOf` text = text
  | otherwise = text ++ "\n"

-- | Byte-level 'trailingNewline' for captured output.
trailingNewlineBytes :: BS.ByteString -> BS.ByteString
trailingNewlineBytes bytes
  | BS.null bytes = bytes
  | BS.last bytes == 10 = bytes
  | otherwise = bytes <> BS.singleton 10

-- | How the terminal cursor should look for a given activity.
data CursorStyle
  = UserCursor
  | RespondingCursor
  | SubagentCursor
  deriving stock (Eq, Show)

-- | User input gets a pink steady cursor; a responding model gets a teal
-- steady cursor, and a running subagent gets blue. The cursor is blinked by
-- toggling 'hideCursorText' and 'showCursorText', because streaming output
-- resets the terminal's own blink timer and would otherwise keep the cursor
-- solid.
cursorStyleText :: CursorStyle -> String
cursorStyleText UserCursor = pinkCursorColor ++ steadyBlockCursor
cursorStyleText RespondingCursor = tealCursorColor ++ steadyBlockCursor
cursorStyleText SubagentCursor = blueCursorColor ++ steadyBlockCursor

-- | Enter a responding scope. The stack is innermost first, so a subagent's
-- blue sits above the main turn's teal.
pushCursorStyle :: CursorStyle -> [CursorStyle] -> [CursorStyle]
pushCursorStyle = (:)

-- | Leave a responding scope and return the style that becomes active again.
-- Popping the last scope returns the user cursor.
popCursorStyle :: [CursorStyle] -> (CursorStyle, [CursorStyle])
popCursorStyle [] = (UserCursor, [])
popCursorStyle [_] = (UserCursor, [])
popCursorStyle (_ : parent : rest) = (parent, parent : rest)

-- | Restore the terminal's default cursor colour and shape, and make sure the
-- cursor is visible.
resetCursorText :: String
resetCursorText = showCursorText ++ resetCursorColor ++ defaultCursorShape

boldVibrantPink,
  boldTeal,
  boldRed,
  dimPinkForeground,
  dimTealForeground,
  dimBlueForeground,
  grayForeground,
  pinkCursorColor,
  tealCursorColor,
  blueCursorColor,
  resetCursorColor,
  hideCursorText,
  showCursorText,
  steadyBlockCursor,
  defaultCursorShape,
  clearToEnd,
  clearLine,
  reset :: String

pinkColour, tealColour, blueColour, redColour :: Ansi.Colour
pinkColour = Ansi.rgb 255 20 147
tealColour = Ansi.rgb 0 255 200
blueColour = Ansi.rgb 0 153 255
redColour = Ansi.rgb 255 85 85

pinkStyle, tealStyle, blueStyle, redStyle, dimPinkStyle, dimTealStyle, dimBlueStyle, grayStyle :: Ansi.Style
pinkStyle = Ansi.bold <> Ansi.foreground pinkColour
tealStyle = Ansi.bold <> Ansi.foreground tealColour
blueStyle = Ansi.bold <> Ansi.foreground blueColour
redStyle = Ansi.bold <> Ansi.foreground redColour
dimPinkStyle = Ansi.darkenStyle Ansi.dimFactor pinkStyle
dimTealStyle = Ansi.darkenStyle Ansi.dimFactor tealStyle
dimBlueStyle = Ansi.darkenStyle Ansi.dimFactor blueStyle
grayStyle = Ansi.darkenStyle Ansi.dimFactor $ Ansi.foreground (Ansi.rgb 255 255 255)

boldVibrantPink = Ansi.styleCode pinkStyle
boldTeal = Ansi.styleCode tealStyle
boldRed = Ansi.styleCode redStyle
dimPinkForeground = Ansi.styleCode dimPinkStyle
dimTealForeground = Ansi.styleCode dimTealStyle
dimBlueForeground = Ansi.styleCode dimBlueStyle
grayForeground = Ansi.styleCode grayStyle
pinkCursorColor = cursorColourCode pinkColour
tealCursorColor = cursorColourCode tealColour
blueCursorColor = cursorColourCode blueColour
resetCursorColor = "\ESC]112\a"
hideCursorText = hideCursorCode
showCursorText = showCursorCode
steadyBlockCursor = "\ESC[2 q"
defaultCursorShape = "\ESC[0 q"
clearToEnd = clearFromCursorToScreenEndCode
-- ansi-terminal's 'clearLineCode' clears the whole line; keep the prompt prefix
-- by clearing only from the cursor to the end.
clearLine = "\ESC[K"
reset = Ansi.styleCode Ansi.reset

-- | Encode a 24-bit RGB colour as an OSC 12 cursor-colour sequence.
cursorColourCode :: Ansi.Colour -> String
cursorColourCode colour =
  let (red, green, blue) = Ansi.colourChannels colour
   in "\ESC]12;#" ++ hex red ++ hex green ++ hex blue ++ "\a"
  where
    hex channel = map toUpper (pad (showHex channel ""))
    pad [digit] = '0' : [digit]
    pad digits = digits
