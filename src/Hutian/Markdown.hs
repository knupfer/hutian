-- | Lightweight streaming ANSI highlighter for Markdown replies. Complete lines
-- are rendered as they arrive, and an incomplete line streams as soon as its
-- block role and inline markup are settled. Tables are buffered until their
-- last row so columns can be aligned to the terminal.
module Hutian.Markdown
  ( MarkdownFlavor (..)
  , MarkdownState
  , defaultMarkdownWidth
  , initialMarkdownState
  , initialMarkdownStateWithWidth
  , renderMarkdown
  , renderMarkdownComplete
  , renderMarkdownWith
  , renderMarkdownRows
  , renderMarkdownRowsWrapped
  , finishMarkdown
  , finishMarkdownWith
  ) where

import Data.Char
  ( isDigit
  , isSpace
  )
import Data.Foldable (toList)
import Data.List
  ( dropWhileEnd
  , intercalate
  , isPrefixOf
  , transpose
  )
import Data.Maybe (isNothing)
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import qualified Data.Text as Text
import qualified Hutian.Ansi as Ansi
import Hutian.Fence
  ( Fence
  , fenceStart
  , headingLevel
  , isFenceClose
  )
import Hutian.Highlight
  ( codeStyle
  , dimCodeStyle
  , highlightLatexText
  , highlightLines
  , sanitize
  , sanitizeChar
  )
import Hutian.Width (charDisplayWidth, displayWidth, takeWidth)

data MarkdownState = MarkdownState
  { markdownFence :: Maybe FenceBuffer
  , markdownPartial :: String
  -- | How the incomplete line was rendered before this chunk. Once a line is
  -- committed to a block role, later chunks continue in the same role.
  , markdownLineStream :: Maybe LineStream
  , markdownTable :: Maybe TableState
  , markdownWidth :: Int
  }

-- | An open fenced code block. The marker and language are only meaningful
-- while the block is open, so they live with the buffered lines.
data FenceBuffer = FenceBuffer
  { fenceMarker :: Fence
  , fenceLanguage :: String
  , fenceLines :: [String]
  }

-- | The width used by the pure Markdown renderer when no terminal width is
-- supplied. Callers with a terminal should use
-- 'initialMarkdownStateWithWidth'.
defaultMarkdownWidth :: Int
defaultMarkdownWidth = 80

initialMarkdownState :: MarkdownState
initialMarkdownState = initialMarkdownStateWithWidth defaultMarkdownWidth

initialMarkdownStateWithWidth :: Int -> MarkdownState
initialMarkdownStateWithWidth width =
  MarkdownState
    { markdownFence = Nothing
    , markdownPartial = ""
    , markdownLineStream = Nothing
    , markdownTable = Nothing
    , markdownWidth = max 1 width
    }

data Alignment
  = AlignLeft
  | AlignCenter
  | AlignRight
  deriving stock (Eq, Show)

data CellRole
  = HeaderCell
  | BodyCell
  deriving stock (Eq, Show)

-- | A header candidate is held for one line so the next line can confirm it is
-- a delimiter row. Once confirmed, rows are buffered until a non-row line.
data TableState
  = TableCandidate String
  | TableOpen TableBuffer

-- | A table is buffered until the first non-row line, because column widths are
-- only known after the last row. The source lines are kept so a table that
-- cannot fit the terminal can fall back to its original text. Rows and source
-- lines are sequences so adding a row stays constant time.
data TableBuffer = TableBuffer
  { tableHeaderCells :: [String]
  , tableAlignments :: [Alignment]
  , tableRows :: Seq [String]
  , tableSourceLines :: Seq String
  }

-- | Whether output uses the normal palette or a dim base colour, as used by
-- reasoning blocks and subagent answers.
data MarkdownFlavor
  = NormalMarkdown
  | DimMarkdown String
  deriving stock (Eq, Show)

-- | Highlight a chunk of Markdown. Complete lines are rendered normally. For a
-- trailing incomplete line, everything whose meaning cannot change is emitted
-- at once: a settled heading, quote, or list marker, or a paragraph prefix up
-- to an unclosed inline construct. The rest waits for the next chunk or
-- 'finishMarkdown'.
renderMarkdown :: MarkdownState -> Text.Text -> (MarkdownState, String)
renderMarkdown = renderMarkdownWith NormalMarkdown

-- | Render a complete Markdown document in one pass. The caller supplies the
-- terminal width and writes the result once; no streaming state is returned.
renderMarkdownComplete :: Int -> String -> String
renderMarkdownComplete width source =
  let (state, rendered) =
        renderMarkdown
          (initialMarkdownStateWithWidth width)
          (Text.pack source)
   in rendered ++ finishMarkdown state

renderMarkdownWith :: MarkdownFlavor -> MarkdownState -> Text.Text -> (MarkdownState, String)
renderMarkdownWith flavor state chunk =
  let context = contextFor flavor
      (completeLines, partial) =
        splitCompleteLines (markdownPartial state ++ Text.unpack chunk)
      state0 = state {markdownPartial = partial}
      (state1, renderedLines) = renderCompleteLines context state0 completeLines
      (state2, streamedOutput) = streamPartial context state1
   in (state2, unlines (concat renderedLines) ++ streamedOutput)

-- | Render complete lines in order. Only the first line can be the remainder of
-- a line whose prefix was already streamed; every later line starts fresh.
renderCompleteLines
  :: MarkdownContext
  -> MarkdownState
  -> [String]
  -> (MarkdownState, [[String]])
renderCompleteLines _ state [] = (state, [])
renderCompleteLines context state (line : rest) =
  let (stateAfterLine, renderedLine)
        | Just role <- markdownLineStream state =
            renderStreamedLine context state role line
        | otherwise = renderLine context state line
      stateAfter = stateAfterLine {markdownLineStream = Nothing}
      (stateFinal, renderedRest) = renderCompleteLines context stateAfter rest
   in (stateFinal, renderedLine : renderedRest)

-- * Streaming

-- | The block role a line was committed to once part of it was emitted. Later
-- chunks continue in the same role, so the renderer cannot change its mind
-- about the block or about inline markup that was already written.
data LineStream
  = StreamParagraph
  | StreamHeading
  | StreamQuote
  | StreamList

-- | Emit the part of the pending line whose meaning is already settled. Block
-- constructs, table candidates, and fence bodies stay buffered until more input
-- resolves them.
streamPartial :: MarkdownContext -> MarkdownState -> (MarkdownState, String)
streamPartial context state
  | isNothing (markdownFence state)
  , isNothing (markdownTable state) =
      case markdownLineStream state of
        Just role -> streamContinuation context state role
        Nothing -> streamStartOfLine context state
  | otherwise = (state, "")

-- | Continue a line whose block role was already emitted. The open block style
-- is still active, so only the role's own text is rendered.
streamContinuation
  :: MarkdownContext
  -> MarkdownState
  -> LineStream
  -> (MarkdownState, String)
streamContinuation context state role =
  let partial = markdownPartial state
      safeLength = streamSafeLength role partial
   in if safeLength <= 0
        then (state, "")
        else
          ( state {markdownPartial = drop safeLength partial}
          , renderStreamContinuation context role (take safeLength partial)
          )

-- | Emit the start of a fresh line when its role is stable. The base colour is
-- opened here and stays open until the line completes.
streamStartOfLine :: MarkdownContext -> MarkdownState -> (MarkdownState, String)
streamStartOfLine context state =
  case streamStart context (markdownPartial state) of
    Just (role, safeLength, rendered) ->
      ( state
          { markdownPartial = drop safeLength (markdownPartial state)
          , markdownLineStream = Just role
          }
      , contextBase context ++ rendered
      )
    Nothing -> (state, "")

-- | Decide how to start streaming a fresh line. A line streams only once its
-- block role is settled and the emitted text cannot be re-parsed differently
-- when more input arrives. Returns the committed role, the number of characters
-- consumed, and their rendering.
streamStart :: MarkdownContext -> String -> Maybe (LineStream, Int, String)
streamStart context line =
  case classifyLine line of
    ParagraphLine
      | not (ambiguousLineStart line)
      , prefixLength > 0 ->
          Just
            ( StreamParagraph
            , prefixLength
            , highlightInline context (take prefixLength line)
            )
    HeadingLine level
      | headingSettled line ->
          Just
            (StreamHeading, length line, renderLineKind context (HeadingLine level) line)
    QuoteLine ->
      Just (StreamQuote, length line, renderLineKind context QuoteLine line)
    ListLine parts
      | listStreamSettled line parts ->
          let rest = listRest parts
              restLength = inlineStablePrefixLength rest
           in Just
                ( StreamList
                , length (listIndent parts) + length (listMarker parts) + restLength
                , renderListStart context parts (take restLength rest)
                )
    _ -> Nothing
  where
    prefixLength = inlineStablePrefixLength line

-- | How much of the remaining text can be emitted now. Inline roles stop before
-- an unclosed construct; heading and quote text has no inline grammar, so all of
-- it is safe.
streamSafeLength :: LineStream -> String -> Int
streamSafeLength role line =
  case role of
    StreamHeading -> length line
    StreamQuote -> length line
    _ -> inlineStablePrefixLength line

renderStreamContinuation :: MarkdownContext -> LineStream -> String -> String
renderStreamContinuation context role =
  case role of
    StreamHeading -> sanitize
    StreamQuote -> sanitize
    _ -> highlightInline context

-- | Finish a line whose prefix was already emitted. The parser is normally
-- called at a newline, so the remaining suffix continues in the same role and
-- the style opened by the prefix is closed here.
renderStreamedLine
  :: MarkdownContext
  -> MarkdownState
  -> LineStream
  -> String
  -> (MarkdownState, [String])
renderStreamedLine context state role line =
  (state, [renderStreamContinuation context role line ++ reset])

-- | A heading is settled once its hash run is followed by a space, so a later
-- hash cannot raise the level. A bare hash run stays buffered.
headingSettled :: String -> Bool
headingSettled line =
  case dropWhile (== ' ') line of
    hashes@('#' : _) ->
      case dropWhile (== '#') hashes of
        ' ' : _ -> True
        _ -> False
    _ -> False

-- | A list marker is settled once it is followed by a space, so it cannot turn
-- into a decimal, and the line can no longer become a thematic break. A bullet
-- such as @-@ or @*@ is ambiguous until some text rules a rule out.
listStreamSettled :: String -> ListParts -> Bool
listStreamSettled line parts =
  not (null (listRest parts)) && not (couldBeRule line)

couldBeRule :: String -> Bool
couldBeRule = couldBeRuleMarker . filter (not . isSpace)

-- | Whether a compact line is a run of one marker character, so it can still
-- become a thematic break. A mixed run such as @-*_@ is an ordinary
-- paragraph and may stream immediately.
couldBeRuleMarker :: String -> Bool
couldBeRuleMarker compact =
  case compact of
    [] -> False
    marker : rest -> isRuleCharacter marker && all (== marker) rest

-- | A prefix that 'classifyLine' still calls a paragraph but that can grow into
-- a block construct. A bare digit run can become an ordered list, and a run of
-- one rule character can become a thematic break.
ambiguousLineStart :: String -> Bool
ambiguousLineStart line =
  onlyDigits line || couldBeRule line

-- | A line made only of digits can still become an ordered list once a period
-- or parenthesis arrives. A trailing space rules that out, so it may stream.
onlyDigits :: String -> Bool
onlyDigits line =
  case dropWhile (== ' ') line of
    [] -> False
    rest -> all isDigit rest

-- | The longest prefix that inline markup parses the same way whether or not
-- more text follows. It stops before an opening delimiter that has not closed
-- yet, because emitting the opener would make its later closing impossible to
-- style. Completed constructs, escapes, and plain characters are safe.
inlineStablePrefixLength :: String -> Int
inlineStablePrefixLength = go 0
  where
    go consumed input =
      case input of
        [] -> consumed
        ('$' : _) -> goLatex consumed input
        ('\\' : '(' : _) -> goLatex consumed input
        ('\\' : '[' : _) -> goLatex consumed input
        '\\' : _ : rest -> go (consumed + 2) rest
        ['\\'] -> consumed
        '`' : rest ->
          case codeSpan rest of
            Just (code, after) -> go (consumed + length code + 2) after
            Nothing -> consumed
        '*' : '*' : rest -> goEmphasis 2 "**" consumed rest
        '_' : '_' : rest -> goEmphasis 2 "__" consumed rest
        '~' : '~' : rest -> goEmphasis 2 "~~" consumed rest
        '*' : rest -> goEmphasis 1 "*" consumed rest
        '_' : rest -> goEmphasis 1 "_" consumed rest
        ['~'] -> consumed
        '~' : rest -> go (consumed + 1) rest
        '[' : rest ->
          case linkSpan rest of
            Just (text, url, more) ->
              go (consumed + length text + length url + 4) more
            Nothing -> consumed
        _ : rest -> go (consumed + 1) rest

    goEmphasis delimiterLength delimiter consumed rest =
      case breakOn delimiter rest of
        Just (body, after) ->
          go (consumed + length body + 2 * delimiterLength) after
        Nothing -> consumed

    goLatex consumed input =
      case inlineLatex input of
        Just (snippet, after) -> go (consumed + latexSnippetLength snippet) after
        Nothing -> consumed

-- | Highlight already-wrapped Markdown rows for a live editor. Every input row
-- produces exactly one output row, so the result can be rendered while the
-- user is still typing. Fenced code blocks are highlighted across rows. Tables
-- are left as typed because aligning them would require changing the row count.
renderMarkdownRows :: [String] -> [String]
renderMarkdownRows = go Nothing
  where
    context = contextFor NormalMarkdown
    colours = contextColours context

    go Nothing [] = []
    go Nothing (row : rest) =
      case fenceStart row of
        Just (fence, language) ->
          renderFenceMarker context row : go (Just (fence, language, [])) rest
        Nothing -> renderNormal context row : go Nothing rest
    go (Just (fence, language, body)) (row : rest)
      | isFenceClose fence row =
          highlightCode colours language (reverse body)
            ++ [renderFenceMarker context row]
            ++ go Nothing rest
      | otherwise = go (Just (fence, language, row : body)) rest
    go (Just (_, language, body)) [] =
      highlightCode colours language (reverse body)

-- | Highlight logical Markdown rows and wrap them to the given terminal width.
-- Unlike 'renderMarkdownRows', the input rows are whole source lines, so inline
-- markup can span the wrapped rows. Each output row reopens the style that was
-- active where it starts; the caller still resets at the end of a row.
renderMarkdownRowsWrapped :: Int -> [String] -> [String]
renderMarkdownRowsWrapped width =
  concatMap (wrapStyled (max 1 width)) . renderMarkdownRows

-- | Wrap one styled row, carrying ANSI style across the wrap boundary. Only
-- printable characters count toward the width; escape sequences are copied to
-- the row where they take effect.
wrapStyled :: Int -> String -> [String]
wrapStyled width input
  | null input = [""]
  | otherwise = reverse (go [] "" 0 False "" "" input)
  where
    go chunks chunk used hasChar pending active rest =
      case rest of
        [] -> (chunk ++ pending) : chunks
        '\ESC' : _ ->
          let (escape, after) = ansiEscape rest
           in go chunks chunk used hasChar (pending ++ escape) (advanceActive active escape) after
        char : after ->
          let charWidth = charDisplayWidth char
           in if charWidth > 0 && hasChar && used + charWidth > width
                then
                  go
                    (chunk : chunks)
                    (active ++ pending)
                    0
                    False
                    ""
                    active
                    (char : after)
                else
                  go
                    chunks
                    (chunk ++ pending ++ [char])
                    (used + charWidth)
                    True
                    ""
                    active
                    after

-- | Split one ANSI escape sequence from the start of a string. Incomplete
-- sequences are kept as they are so a truncated paste cannot be lost.
ansiEscape :: String -> (String, String)
ansiEscape ('\ESC' : '[' : rest) =
  let (parameters, after) = span isCsiParameter rest
   in case after of
        final : more -> ('\ESC' : '[' : parameters ++ [final], more)
        [] -> ("\ESC[" ++ parameters, [])
ansiEscape ('\ESC' : ']' : rest) =
  let (body, after) = break isOscEnd rest
   in case after of
        '\a' : more -> ("\ESC]" ++ body ++ "\a", more)
        '\ESC' : '\\' : more -> ("\ESC]" ++ body ++ "\ESC\\", more)
        _ -> ("\ESC]" ++ body, [])
ansiEscape ('\ESC' : character : rest) = (['\ESC', character], rest)
ansiEscape input = splitAt 1 input

isCsiParameter :: Char -> Bool
isCsiParameter character = character < '@' || character > '~'

isOscEnd :: Char -> Bool
isOscEnd character = character == '\a' || character == '\ESC'

-- | Track the SGR state that is still in effect. A full reset clears it; other
-- SGR sequences append in order, so reopening them reproduces the state.
advanceActive :: String -> String -> String
advanceActive active escape
  | escape `elem` ["\ESC[0m", "\ESC[m"] = ""
  | isSgr escape = active ++ escape
  | otherwise = active
  where
    isSgr value = case value of
      '\ESC' : '[' : rest -> case reverse rest of
        'm' : _ -> True
        _ -> False
      _ -> False

finishMarkdown :: MarkdownState -> String
finishMarkdown = finishMarkdownWith NormalMarkdown

finishMarkdownWith :: MarkdownFlavor -> MarkdownState -> String
finishMarkdownWith flavor state =
  let context = contextFor flavor
      (afterPartial, partialLines) = finishPartialLine context state
      (afterTable, tableLines) = flushTable context afterPartial
      (_, fenceLines) = flushFence context afterTable
   in intercalate "\n" (partialLines ++ tableLines ++ fenceLines)

-- | Flush the trailing incomplete line. A committed line renders its remainder
-- in the same role; an uncommitted one is rendered as a fresh line.
finishPartialLine :: MarkdownContext -> MarkdownState -> (MarkdownState, [String])
finishPartialLine context state =
  case markdownLineStream state of
    Just role ->
      ( state {markdownPartial = "", markdownLineStream = Nothing}
      , [renderStreamContinuation context role (markdownPartial state) ++ reset]
      )
    Nothing
      | null (markdownPartial state) -> (state, [])
      | otherwise -> renderLine context state (markdownPartial state)

splitCompleteLines :: String -> ([String], String)
splitCompleteLines input =
  case break (== '\n') input of
    (_, []) -> ([], input)
    (line, _ : rest) ->
      let (lines', remainder) = splitCompleteLines rest
       in (line : lines', remainder)

renderLine :: MarkdownContext -> MarkdownState -> String -> (MarkdownState, [String])
renderLine context state line =
  case markdownFence state of
    Just buffer
      | isFenceClose (fenceMarker buffer) line ->
          let (next, codeLines) = flushFence context state
           in ( next
              , codeLines
                  ++ [renderOutput (contextBase context) (renderFenceMarker context line)]
              )
      | otherwise ->
          ( state
              { markdownFence =
                  Just buffer {fenceLines = line : fenceLines buffer}
              }
          , []
          )
    Nothing -> renderOutsideFence context state line

-- | Render a line outside a fenced code block. A fence start opens a new block.
-- A line with a pipe is held for one line so the next line can confirm it is a
-- table header; an open table holds every row until a non-row line arrives.
renderOutsideFence :: MarkdownContext -> MarkdownState -> String -> (MarkdownState, [String])
renderOutsideFence context state line =
  case markdownTable state of
    Just (TableOpen table) ->
      case appendTableRow line table of
        Just table' -> (state {markdownTable = Just (TableOpen table')}, [])
        Nothing -> flushThenRender state
    Just (TableCandidate header) ->
      case startTable header line of
        Just table ->
          (state {markdownTable = Just (TableOpen table)}, [])
        Nothing -> flushThenRender state
    Nothing ->
      case classifyLine line of
        FenceLine fence language ->
          ( state
              { markdownFence = Just (FenceBuffer fence language [])
              }
          , [renderOutput (contextBase context) (renderFenceMarker context line)]
          )
        TableLine ->
          (state {markdownTable = Just (TableCandidate line)}, [])
        kind ->
          (state, [renderOutput (contextBase context) (renderLineKind context kind line)])
  where
    flushThenRender current =
      let (afterTable, tableLines) = flushTable context current
          (afterLine, lineLines) = renderOutsideFence context afterTable line
       in (afterLine, tableLines ++ lineLines)

flushTable :: MarkdownContext -> MarkdownState -> (MarkdownState, [String])
flushTable context state =
  case markdownTable state of
    Nothing -> (state, [])
    Just (TableCandidate line) ->
      ( state {markdownTable = Nothing}
      , [renderOutput (contextBase context) (renderNormal context line)]
      )
    Just (TableOpen table) ->
      ( state {markdownTable = Nothing}
      , renderTable context (markdownWidth state) table
      )

renderOutput :: String -> String -> String
renderOutput base rendered = base ++ rendered ++ reset

flushFence :: MarkdownContext -> MarkdownState -> (MarkdownState, [String])
flushFence context state =
  case markdownFence state of
    Nothing -> (state, [])
    Just buffer ->
      let codeLines = reverse (fenceLines buffer)
          renderedLines =
            highlightCode (contextColours context) (fenceLanguage buffer) codeLines
       in ( state {markdownFence = Nothing}
          , map (renderOutput (contextBase context)) renderedLines
          )

-- * Line kinds

-- | The block role of a line. The renderer and the streaming scanner share
-- this classification so a prefix is emitted only when both agree that it is
-- an ordinary paragraph.
data LineKind
  = BlankLine
  | FenceLine Fence String
  | RuleLine
  | HeadingLine Int
  | QuoteLine
  | ListLine ListParts
  | TableLine
  | ParagraphLine

-- | Classify a line using the same rules the renderer applies. A blank line is
-- kept separate from a paragraph because it can never be emitted early.
classifyLine :: String -> LineKind
classifyLine line
  | null (trim line) = BlankLine
  | Just (fence, language) <- fenceStart line = FenceLine fence language
  | isHorizontalRule line = RuleLine
  | Just level <- headingLevel line = HeadingLine level
  | isBlockQuote line = QuoteLine
  | Just parts <- listParts line = ListLine parts
  | hasUnescapedPipe line = TableLine
  | otherwise = ParagraphLine

renderNormal :: MarkdownContext -> String -> String
renderNormal context line = renderLineKind context (classifyLine line) line

-- | Render a line according to its block role. A fence start is shown as its
-- marker here; opening and closing the fence belongs to 'renderLine'.
renderLineKind :: MarkdownContext -> LineKind -> String -> String
renderLineKind context kind line =
  case kind of
    BlankLine -> highlightInline context line
    FenceLine _ _ -> renderFenceMarker context line
    RuleLine -> styled (coloursRule colours) line
    HeadingLine level -> Ansi.styleCode (coloursHeading colours level) ++ sanitize line
    QuoteLine -> Ansi.styleCode (coloursQuote colours) ++ sanitize line
    ListLine parts -> renderListParts context parts
    TableLine -> highlightInline context line
    ParagraphLine -> highlightInline context line
  where
    colours = contextColours context

renderFenceMarker :: MarkdownContext -> String -> String
renderFenceMarker context line =
  resetInlineStyle
    ++ Ansi.styleCode (coloursDelimiter (contextColours context))
    ++ sanitize line
    ++ baseStyle context

isHorizontalRule :: String -> Bool
isHorizontalRule line =
  let compact = filter (not . isSpace) line
   in length compact >= 3 && couldBeRuleMarker compact

-- | The characters a thematic break is made of. Shared with the streaming
-- scanner so a short run of them is not emitted as prose.
isRuleCharacter :: Char -> Bool
isRuleCharacter character = character `elem` ("-*_" :: String)

isBlockQuote :: String -> Bool
isBlockQuote line =
  case dropWhile (== ' ') line of
    '>' : _ -> True
    _ -> False

spaceFollows :: String -> Bool
spaceFollows value =
  case value of
    [] -> True
    ' ' : _ -> True
    _ -> False

data ListParts = ListParts
  { listIndent :: String
  , listMarker :: String
  , listRest :: String
  }

listParts :: String -> Maybe ListParts
listParts line =
  let (indent, rest) = span (== ' ') line
   in case rest of
        marker : after
          | marker `elem` ("-*+" :: String)
          , spaceFollows after ->
              Just (ListParts indent [marker] after)
        _ ->
          let (digits, afterDigits) = span isDigit rest
           in case afterDigits of
                delimiter : after
                  | not (null digits)
                  , delimiter `elem` (".)" :: String)
                  , spaceFollows after ->
                      Just (ListParts indent (digits ++ [delimiter]) after)
                _ -> Nothing

renderListParts :: MarkdownContext -> ListParts -> String
renderListParts context parts = renderListStart context parts (listRest parts)

-- | Render a list indentation and marker, then inline-highlight the part of the
-- item text that is being shown. Shared by a complete line and the live stream.
renderListStart :: MarkdownContext -> ListParts -> String -> String
renderListStart context parts rest =
  listIndent parts
    ++ Ansi.styleCode (coloursMarker (contextColours context))
    ++ listMarker parts
    ++ baseStyle context
    ++ highlightInline context rest


-- * Tables

startTable :: String -> String -> Maybe TableBuffer
startTable headerLine delimiterLine = do
  headerCells <- parseTableRow headerLine
  alignments <- parseDelimiter delimiterLine
  if length headerCells == length alignments
    then
      Just
        TableBuffer
          { tableHeaderCells = headerCells
          , tableAlignments = alignments
          , tableRows = Seq.empty
          , tableSourceLines = Seq.fromList [headerLine, delimiterLine]
          }
    else Nothing

appendTableRow :: String -> TableBuffer -> Maybe TableBuffer
appendTableRow line table = do
  cells <- parseTableRow line
  pure
    table
      { tableRows =
          tableRows table |> normalizeRow (length (tableAlignments table)) cells
      , tableSourceLines = tableSourceLines table |> line
      }

parseTableRow :: String -> Maybe [String]
parseTableRow line =
  let text = trim line
   in case splitOnPipes text of
        [_] -> Nothing
        cells ->
          let withoutLeading = if startsWithPipe text then drop 1 cells else cells
              withoutTrailing =
                if endsWithUnescapedPipe text
                  then dropLast withoutLeading
                  else withoutLeading
           in Just (map trim withoutTrailing)
  where
    dropLast [] = []
    dropLast values = init values

parseDelimiter :: String -> Maybe [Alignment]
parseDelimiter line = do
  cells <- parseTableRow line
  if null cells then Nothing else traverse delimiterCell cells
  where
    delimiterCell cell =
      let trimmed = trim cell
          (leftAligned, afterLeft) =
            case trimmed of
              ':' : rest -> (True, rest)
              _ -> (False, trimmed)
          (rightAligned, core) =
            case reverse afterLeft of
              ':' : rest -> (True, reverse rest)
              _ -> (False, afterLeft)
       in if not (null core) && all (== '-') core
            then
              Just $ case (leftAligned, rightAligned) of
                (True, True) -> AlignCenter
                (False, True) -> AlignRight
                _ -> AlignLeft
            else Nothing

hasUnescapedPipe :: String -> Bool
hasUnescapedPipe line = length (splitOnPipes (trim line)) > 1

startsWithPipe :: String -> Bool
startsWithPipe text =
  case text of
    '|' : _ -> True
    _ -> False

endsWithUnescapedPipe :: String -> Bool
endsWithUnescapedPipe text =
  case reverse text of
    '|' : rest -> even (length (takeWhile (== '\\') rest))
    _ -> False

-- | Split a table row on pipes outside code spans. An escaped pipe outside a
-- code span becomes a literal pipe; backslashes elsewhere are preserved.
splitOnPipes :: String -> [String]
splitOnPipes = go [] [] 0
  where
    go cells current codeTicks input =
      case input of
        [] -> reverse (reverse current : cells)
        '\\' : '|' : rest
          | codeTicks == 0 -> go cells ('|' : current) codeTicks rest
        '\\' : character : rest ->
          go cells (character : '\\' : current) codeTicks rest
        ['\\'] -> go cells ('\\' : current) codeTicks []
        '`' : rest ->
          let (ticks, after) = span (== '`') rest
              run = '`' : ticks
              runLength = length run
           in if codeTicks == 0
                then go cells (reverse run ++ current) runLength after
                else
                  if codeTicks == runLength
                    then go cells (reverse run ++ current) 0 after
                    else go cells (reverse run ++ current) codeTicks after
        '|' : rest
          | codeTicks == 0 -> go (reverse current : cells) [] 0 rest
          | otherwise -> go cells ('|' : current) codeTicks rest
        character : rest -> go cells (character : current) codeTicks rest

normalizeRow :: Int -> [String] -> [String]
normalizeRow count cells = take count (cells ++ repeat "")

renderTable :: MarkdownContext -> Int -> TableBuffer -> [String]
renderTable context width table =
  case tableWidths width table of
    Nothing ->
      map
        (renderOutput base . renderNormal context)
        (toList (tableSourceLines table))
    Just widths ->
      let headerChunks = wrapCells widths (tableHeaderCells table)
          bodyChunks =
            [ wrapCells widths (normalizeRow columnCount row)
            | row <- toList (tableRows table)
            ]
          headerLines =
            renderPhysicalRows
              context
              widths
              HeaderCell
              (tableAlignments table)
              ""
              headerChunks
          separator = renderSeparator context widths
          stripe = Ansi.styleCode (coloursTableStripe (contextColours context))
          bodyLines =
            concat
              [ renderPhysicalRows
                  context
                  widths
                  BodyCell
                  (tableAlignments table)
                  (if even index then stripe else "")
                  chunks
              | (index, chunks) <- zip [0 :: Int ..] bodyChunks
              ]
       in headerLines ++ [separator] ++ bodyLines
  where
    base = contextBase context
    columnCount = length (tableAlignments table)

renderPhysicalRows
  :: MarkdownContext
  -> [Int]
  -> CellRole
  -> [Alignment]
  -> String
  -> [[String]]
  -> [String]
renderPhysicalRows context widths role alignments rowStyle chunks =
  [ renderOutput base (restoreRowBackground rowStyle (renderRow (chunksAt index)))
  | index <- [0 .. height - 1]
  ]
  where
    base = contextBase context
    pipe = renderPipe context
    height = maximum (1 : map length chunks)
    chunksAt index = map (chunkAt index) chunks
    chunkAt index column =
      case drop index column of
        cell : _ -> cell
        [] -> ""
    renderRow cells =
      pipe
        ++ concat
          [ " "
              ++ renderCell context role alignment width cell
              ++ " "
              ++ pipe
          | (alignment, width, cell) <- zip3 alignments widths cells
          ]

-- | Apply a row style and restore it after any full reset inside a cell. Inline
-- LaTeX highlighting wraps its output in resets, which would otherwise punch a
-- hole in a striped row's background.
restoreRowBackground :: String -> String -> String
restoreRowBackground "" rendered = rendered
restoreRowBackground background rendered = background ++ go rendered
  where
    go input =
      case breakOn reset input of
        Just (before, after) -> before ++ reset ++ background ++ go after
        Nothing -> input

renderCell :: MarkdownContext -> CellRole -> Alignment -> Int -> String -> String
renderCell context role alignment width raw =
  replicate leftPadding ' '
    ++ startStyle
    ++ highlightInline cellContext raw
    ++ endStyle
    ++ replicate rightPadding ' '
  where
    colours = contextColours context
    missing = max 0 (width - displayWidth raw)
    (leftPadding, rightPadding) =
      case alignment of
        AlignLeft -> (0, missing)
        AlignRight -> (missing, 0)
        AlignCenter -> (missing `div` 2, missing - missing `div` 2)
    startStyle =
      case role of
        HeaderCell -> Ansi.styleCode (coloursBold colours)
        BodyCell -> ""
    cellContext =
      case role of
        HeaderCell -> context {contextRestore = startStyle}
        BodyCell -> context
    endStyle = baseStyle context

renderPipe :: MarkdownContext -> String
renderPipe context =
  Ansi.styleCode (coloursRule (contextColours context))
    ++ "|"
    ++ endRuleStyle context

renderSeparator :: MarkdownContext -> [Int] -> String
renderSeparator context widths =
  renderOutput base $
    pipe
      ++ concat
        [ " "
            ++ Ansi.styleCode (coloursRule colours)
            ++ replicate width '-'
            ++ endRuleStyle context
            ++ " "
            ++ pipe
        | width <- widths
        ]
  where
    base = contextBase context
    colours = contextColours context
    pipe = renderPipe context

-- | Leave a faint rule without leaving the faint intensity active for the
-- cells that follow it.
endRuleStyle :: MarkdownContext -> String
endRuleStyle = baseStyle

wrapCells :: [Int] -> [String] -> [[String]]
wrapCells widths cells =
  zipWith wrapCell widths (map tableCellText cells)

tableCellText :: String -> String
tableCellText = map replaceTab . sanitize
  where
    replaceTab '\t' = ' '
    replaceTab character = character

tableWidths :: Int -> TableBuffer -> Maybe [Int]
tableWidths width table
  | columnCount <= 0 = Nothing
  | width < overhead + minTableColumnWidth * columnCount = Nothing
  | otherwise = Just (fitWidths (width - overhead) naturalWidths)
  where
    columnCount = length (tableAlignments table)
    overhead = 4 + 3 * (columnCount - 1)
    columns = transpose (tableHeaderCells table : toList (tableRows table))
    naturalWidths =
      map
        (max minTableColumnWidth . widestColumn)
        columns
    widestColumn =
      foldr (max . displayWidth . tableCellText) 0

minTableColumnWidth :: Int
minTableColumnWidth = 3

fitWidths :: Int -> [Int] -> [Int]
fitWidths available widths =
  if sum widths <= available
    then widths
    else shrink (sum widths) widths
  where
    shrink total current
      | total <= available = current
      | otherwise =
          case widestIndex current of
            Just (widest, index)
              | widest > minTableColumnWidth ->
                  shrink (total - 1) (decrementAt index current)
            _ -> current
    decrementAt index =
      zipWith
        (\position value -> if position == index then value - 1 else value)
        [0 :: Int ..]

-- | The widest column and its index. 'Nothing' for an empty list, so the shrink
-- loop cannot fail on a missing maximum.
widestIndex :: [Int] -> Maybe (Int, Int)
widestIndex = go 0 Nothing
  where
    go _ best [] = best
    go index best (value : rest) =
      case best of
        Just (widest, _) | widest >= value -> go (index + 1) best rest
        _ -> go (index + 1) (Just (value, index)) rest

-- | Wrap one table cell at spaces. A word that does not fit is kept whole,
-- because breaking it would leave a fragment on a line that does not start at a
-- space. A wrapped line never starts with the space that was consumed.
wrapCell :: Int -> String -> [String]
wrapCell width text
  | null text = [""]
  | width <= 0 = [text]
  | otherwise = go text
  where
    go input
      | null input = []
      | otherwise =
          let (chunk, rest) = takeWidth width input
           in if null rest
                then [chunk]
                else case splitLastSpace chunk of
                  Just (line, afterChunk) ->
                    line : go (dropSpaces (afterChunk ++ rest))
                  Nothing ->
                    -- The chunk is part of a word that extends past the width.
                    -- Keep the whole word; only a following space ends the line.
                    let (word, afterWord) = break (== ' ') rest
                     in (chunk ++ word) : go (dropSpaces afterWord)

    dropSpaces = dropWhile (== ' ')

-- | Split at the last space, dropping that space. 'Nothing' means the chunk has
-- no space to wrap at.
splitLastSpace :: String -> Maybe (String, String)
splitLastSpace text =
  case break (== ' ') (reverse text) of
    (_, []) -> Nothing
    (after, _ : before) -> Just (reverse before, reverse after)

trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace

highlightCode :: MarkdownColours -> String -> [String] -> [String]
highlightCode _ _ [] = []
highlightCode colours language codeLines =
  case highlightLines styledCodeStyle language codeLines of
    Just rendered | length rendered == length codeLines -> rendered
    _ -> fallback
  where
    styledCodeStyle = dimCodeStyle (coloursScale colours) codeStyle
    fallback = map (styled (coloursCode colours)) codeLines

highlightInline :: MarkdownContext -> String -> String
highlightInline context = go
  where
    colours = contextColours context
    codeColour = Ansi.styleCode (coloursCode colours)
    boldColour = Ansi.styleCode (coloursBold colours)
    italicColour = Ansi.styleCode (coloursItalic colours)
    linkColour = Ansi.styleCode (coloursLink colours)
    latexStyle = dimCodeStyle (coloursScale colours) codeStyle
    delimiterColour = Ansi.styleCode (coloursDelimiter colours)

    go input
      | Just (snippet, after) <- inlineLatex input =
          latexSnippetText snippet ++ go after
    go [] = ""
    go ('`' : rest) =
      case codeSpan rest of
        Just (code, after) ->
          faintMarkup "`"
            ++ codeColour
            ++ sanitize code
            ++ faintMarkup "`"
            ++ go after
        Nothing -> '`' : go rest
    go ('*' : '*' : rest) =
      emphasis "**" boldColour rest
    go ('_' : '_' : rest) =
      emphasis "__" boldColour rest
    go ('~' : '~' : rest) =
      emphasis "~~" Ansi.strikeCode rest
    go ('*' : rest) =
      emphasis "*" italicColour rest
    go ('_' : rest) =
      emphasis "_" italicColour rest
    go ('[' : rest) =
      case linkSpan rest of
        Just (text, url, more) ->
          faintMarkup "["
            ++ linkColour
            ++ sanitize text
            ++ faintMarkup "]("
            ++ linkColour
            ++ sanitize url
            ++ faintMarkup ")"
            ++ go more
        Nothing -> '[' : go rest
    go ('\\' : character : rest) =
      '\\' : sanitizeChar character : go rest
    go (character : rest) =
      sanitizeChar character : go rest

    emphasis delimiter start rest =
      case breakOn delimiter rest of
        Just (body, after) ->
          faintMarkup delimiter
            ++ start
            ++ sanitize body
            ++ faintMarkup delimiter
            ++ go after
        Nothing -> delimiter ++ go rest

    -- | Draw a piece of markup in the faint foreground without any of the
    -- styles of the content it delimits. Reset the attributes first, then
    -- restore the ambient style so the content that follows starts clean.
    faintMarkup value =
      resetInlineStyle
        ++ delimiterColour
        ++ value
        ++ ambientStyle context

    latexSnippetText snippet =
      faintMarkup (latexOpen snippet)
        ++ latexBodyText (latexBody snippet)
        ++ faintMarkup (latexClose snippet)

    latexBodyText body =
      case highlightLatexText latexStyle body of
        Just rendered -> rendered
        Nothing -> codeColour ++ sanitize body

-- | An inline LaTeX snippet split from its delimiters. Only the body is lexed,
-- so the LaTeX lexer highlights the source instead of entering math mode and
-- colouring the whole snippet with the uniform math token style.
data LatexSnippet = LatexSnippet
  { latexOpen :: String
  , latexBody :: String
  , latexClose :: String
  }

latexSnippetLength :: LatexSnippet -> Int
latexSnippetLength snippet =
  length (latexOpen snippet) + length (latexBody snippet) + length (latexClose snippet)

-- | The body and remainder of a code span whose opening backtick has been
-- consumed. Shared by the renderer and the streaming stability scan so both
-- agree on where a code span ends.
codeSpan :: String -> Maybe (String, String)
codeSpan rest =
  case break (== '`') rest of
    (body, '`' : after) -> Just (body, after)
    _ -> Nothing

-- | The label, destination, and remainder of a link whose opening bracket has
-- been consumed. Shared by the renderer and the streaming stability scan.
linkSpan :: String -> Maybe (String, String, String)
linkSpan rest =
  case break (== ']') rest of
    (text, ']' : '(' : after) ->
      case break (== ')') after of
        (url, ')' : more) -> Just (text, url, more)
        _ -> Nothing
    _ -> Nothing

-- | Consume an inline LaTeX snippet at the start of the input, returning its
-- delimiters, body, and the remaining input. Supported forms are @$...$@,
-- @$$...$$@, @\\(...\\)@, and @\\[...\\]@. An opening @$@ must be followed by
-- a non-space, and its closing @$@ must not be preceded by a space, so ordinary
-- prices are left alone.
inlineLatex :: String -> Maybe (LatexSnippet, String)
inlineLatex input =
  case input of
    '$' : '$' : rest -> snippet "$$" "$$" <$> breakOn "$$" rest
    '$' : rest@(character : _)
      | not (isSpace character) -> snippet "$" "$" <$> mathClose rest
    '\\' : '(' : rest -> snippet "\\(" "\\)" <$> breakOn "\\)" rest
    '\\' : '[' : rest -> snippet "\\[" "\\]" <$> breakOn "\\]" rest
    _ -> Nothing
  where
    snippet open close (body, after) = (LatexSnippet open body close, after)

-- | Find the closing @$@ of inline math. An escaped @\\$@ is skipped, and the
-- closing delimiter must not follow whitespace. A code span is skipped so a
-- @$@ inside one cannot close the math. A backslash or backtick at the end of
-- the input is unresolved, because the next chunk could close it and change
-- where the math ends.
mathClose :: String -> Maybe (String, String)
mathClose = go ""
  where
    go _ [] = Nothing
    go _ ['\\'] = Nothing
    go prefix ('\\' : character : rest) = go (character : '\\' : prefix) rest
    go prefix@(previous : _) ('$' : rest)
      | not (isSpace previous) = Just (reverse prefix, rest)
    go _ ('$' : _) = Nothing
    go prefix ('`' : rest) =
      case codeSpan rest of
        Just (code, after) ->
          go (reverse ('`' : code ++ "`") ++ prefix) after
        Nothing -> Nothing
    go prefix (character : rest) = go (character : prefix) rest

breakOn :: String -> String -> Maybe (String, String)
breakOn needle = go ""
  where
    go _ [] = Nothing
    go prefix input@(character : rest)
      | needle `isPrefixOf` input =
          Just (reverse prefix, drop (length needle) input)
      | otherwise = go (character : prefix) rest

styled :: Ansi.Style -> String -> String
styled colour value = Ansi.styleCode colour ++ sanitize value

restoreForeground :: String -> String
restoreForeground base
  | null base = Ansi.styleCode Ansi.defaultForeground
  | otherwise = base

-- | Turn off every inline attribute. A delimiter or block marker must not
-- inherit bold, italic, underline, or strikethrough from surrounding text.
resetInlineStyle :: String
resetInlineStyle =
  Ansi.styleCode Ansi.normalIntensity
    ++ Ansi.styleCode Ansi.noItalic
    ++ Ansi.styleCode Ansi.noUnderline
    ++ Ansi.noStrikeCode

-- | Leave the terminal in the context's base style, without ambient emphasis.
baseStyle :: MarkdownContext -> String
baseStyle context =
  resetInlineStyle ++ restoreForeground (contextBase context)

-- | Leave the terminal in the style that inline content should continue in.
-- This is the base style for ordinary text and bold for a table header.
ambientStyle :: MarkdownContext -> String
ambientStyle context = resetInlineStyle ++ contextRestore context

-- | Rendering context: the base colour for subordinate text and the palette to
-- use. Dim output gets a base colour and a dimmed accent palette.
data MarkdownContext = MarkdownContext
  { contextBase :: String
  , -- | The style to restore after an inline span resets its own attributes.
    -- Usually the base foreground; a table header also restores bold.
    contextRestore :: String
  , contextColours :: MarkdownColours
  }

contextFor :: MarkdownFlavor -> MarkdownContext
contextFor NormalMarkdown =
  MarkdownContext
    { contextBase = ""
    , contextRestore = restoreForeground ""
    , contextColours = normalColours
    }
contextFor (DimMarkdown base) =
  MarkdownContext
    { contextBase = base
    , contextRestore = restoreForeground base
    , contextColours = dimColours
    }

data MarkdownColours = MarkdownColours
  { coloursBold :: Ansi.Style
  , coloursItalic :: Ansi.Style
  , coloursCode :: Ansi.Style
  , coloursDelimiter :: Ansi.Style
  , coloursRule :: Ansi.Style
  , coloursQuote :: Ansi.Style
  , coloursMarker :: Ansi.Style
  , coloursLink :: Ansi.Style
  , coloursHeading :: Int -> Ansi.Style
  , -- | A low-contrast background for alternating table body rows.
    coloursTableStripe :: Ansi.Style
  , coloursScale :: Double
  }

reset :: String
reset = Ansi.styleCode Ansi.reset

-- | The Markdown palette is grouped by role so related elements share a hue:
-- headings climb a blue-to-rose ramp, emphasis is warm yellow, code and fence
-- markers are green, links are underlined teal, list markers are peach, and
-- quotes and rules are muted grey.
normalColours :: MarkdownColours
normalColours =
  MarkdownColours
    { coloursBold = Ansi.bold <> Ansi.foreground (Ansi.rgb 249 226 175)
    , coloursItalic = Ansi.italic <> Ansi.foreground (Ansi.rgb 249 226 175)
    , coloursCode = Ansi.foreground (Ansi.rgb 166 227 161)
    , coloursDelimiter = Ansi.faint <> Ansi.foreground (Ansi.rgb 127 132 156)
    , coloursRule = Ansi.faint <> Ansi.foreground (Ansi.rgb 127 132 156)
    , coloursQuote = Ansi.foreground (Ansi.rgb 147 153 178)
    , coloursMarker = Ansi.bold <> Ansi.foreground (Ansi.rgb 250 179 135)
    , coloursLink = Ansi.underline <> Ansi.foreground (Ansi.rgb 148 226 213)
    , coloursHeading = headingColour
    , coloursTableStripe = Ansi.background (Ansi.rgb 27 27 27)
    , coloursScale = 1
    }

-- | Thinking output keeps the normal hues, scaled down so highlighting does
-- not compete with the base colour.
dimColours :: MarkdownColours
dimColours = darkenColours Ansi.dimFactor normalColours

darkenColours :: Double -> MarkdownColours -> MarkdownColours
darkenColours factor colours =
  MarkdownColours
    { coloursBold = Ansi.darkenStyle factor (coloursBold colours)
    , coloursItalic = Ansi.darkenStyle factor (coloursItalic colours)
    , coloursCode = Ansi.darkenStyle factor (coloursCode colours)
    , coloursDelimiter = Ansi.darkenStyle factor (coloursDelimiter colours)
    , coloursRule = Ansi.darkenStyle factor (coloursRule colours)
    , coloursQuote = Ansi.darkenStyle factor (coloursQuote colours)
    , coloursMarker = Ansi.darkenStyle factor (coloursMarker colours)
    , coloursLink = Ansi.darkenStyle factor (coloursLink colours)
    , coloursHeading = Ansi.darkenStyle factor . coloursHeading colours
    , coloursTableStripe = Ansi.darkenStyle factor (coloursTableStripe colours)
    , coloursScale = factor
    }

headingColour :: Int -> Ansi.Style
headingColour level =
  Ansi.bold
    <> Ansi.foreground
      ( case level of
          1 -> Ansi.rgb 137 180 250
          2 -> Ansi.rgb 180 190 254
          3 -> Ansi.rgb 203 166 247
          4 -> Ansi.rgb 245 194 231
          5 -> Ansi.rgb 235 160 172
          _ -> Ansi.rgb 166 173 200
      )
