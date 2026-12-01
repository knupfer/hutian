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
  , renderMarkdownWith
  , renderMarkdownRows
  , finishMarkdown
  , finishMarkdownWith
  ) where

import Data.Char
  ( GeneralCategory (..)
  , generalCategory
  , isDigit
  , isSpace
  )
import Data.List
  ( dropWhileEnd
  , elemIndex
  , intercalate
  , isPrefixOf
  , transpose
  )
import Data.Maybe (isNothing)
import qualified Data.Text as Text
import qualified Hutian.Ansi as Ansi
import Hutian.Highlight
  ( codeStyle
  , dimCodeStyle
  , highlightLatexText
  , highlightLines
  , sanitize
  , sanitizeChar
  )

data MarkdownState = MarkdownState
  { markdownFence :: Maybe Fence
  , markdownFenceLanguage :: String
  , markdownFenceLines :: [String]
  , markdownPartial :: String
  -- | How the incomplete line was rendered before this chunk. Once a line is
  -- committed to a block role, later chunks continue in the same role.
  , markdownLineStream :: Maybe LineStream
  , markdownTable :: Maybe TableState
  , markdownWidth :: Int
  }

data Fence = Fence
  { fenceCharacter :: Char
  , fenceLength :: Int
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
    , markdownFenceLanguage = ""
    , markdownFenceLines = []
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
-- cannot fit the terminal can fall back to its original text.
data TableBuffer = TableBuffer
  { tableHeaderCells :: [String]
  , tableAlignments :: [Alignment]
  , tableRows :: [[String]]
  , tableSourceLines :: [String]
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
    StreamParagraph -> inlineStablePrefixLength line
    StreamList -> inlineStablePrefixLength line
    StreamHeading -> length line
    StreamQuote -> length line

renderStreamContinuation :: MarkdownContext -> LineStream -> String -> String
renderStreamContinuation context role =
  case role of
    StreamParagraph -> highlightInline context
    StreamList -> highlightInline context
    StreamHeading -> sanitize
    StreamQuote -> sanitize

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
couldBeRule line = onlyRuleCharacters (filter (not . isSpace) line)

-- | A prefix that 'classifyLine' still calls a paragraph but that can grow into
-- a block construct. A bare digit run can become an ordered list, and a run of
-- rule characters can become a thematic break.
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

onlyRuleCharacters :: String -> Bool
onlyRuleCharacters compact =
  not (null compact) && all isRuleCharacter compact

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
          case break (== '`') rest of
            (code, '`' : after) -> go (consumed + length code + 2) after
            _ -> consumed
        '*' : '*' : rest -> goEmphasis 2 "**" consumed rest
        '_' : '_' : rest -> goEmphasis 2 "__" consumed rest
        '~' : '~' : rest -> goEmphasis 2 "~~" consumed rest
        '*' : rest -> goEmphasis 1 "*" consumed rest
        '_' : rest -> goEmphasis 1 "_" consumed rest
        ['~'] -> consumed
        '~' : rest -> go (consumed + 1) rest
        '[' : rest ->
          case break (== ']') rest of
            (text, ']' : '(' : after) ->
              case break (== ')') after of
                (url, ')' : more) ->
                  go (consumed + length text + length url + 4) more
                _ -> consumed
            _ -> consumed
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
renderMarkdownRows = go
  where
    context = contextFor NormalMarkdown
    colours = contextColours context
    go [] = []
    go (row : rest) =
      case fenceStart row of
        Just (fence, language) ->
          let (body, afterFence) = break (isFenceClose fence) rest
              (closing, remaining) =
                case afterFence of
                  close : more -> ([close], more)
                  [] -> ([], [])
           in renderFenceMarker context row
                : highlightBody language body
                ++ map (renderFenceMarker context) closing
                ++ go remaining
        Nothing -> renderNormal context row : go rest

    highlightBody language body =
      let highlighted = highlightCode colours language body
       in if length highlighted == length body
            then highlighted
            else map (styled (coloursCode colours)) body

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
    Just fence
      | isFenceClose fence line ->
          let (next, codeLines) = flushFence context state
           in ( next
              , codeLines
                  ++ [renderOutput (contextBase context) (renderFenceMarker context line)]
              )
      | otherwise ->
          ( state { markdownFenceLines = line : markdownFenceLines state }
          , []
          )
    Nothing -> renderOutsideFence context state line

-- | Render a line outside a fenced code block. A fence start opens a new block.
-- A line with a pipe is held for one line so the next line can confirm it is a
-- table header; an open table holds every row until a non-row line arrives.
renderOutsideFence :: MarkdownContext -> MarkdownState -> String -> (MarkdownState, [String])
renderOutsideFence context state line =
  case markdownTable state of
    Just (TableOpen table)
      | isTableBodyRow line ->
          (state {markdownTable = Just (TableOpen (appendTableRow line table))}, [])
      | otherwise -> flushThenRender state
    Just (TableCandidate header) ->
      case startTable header line of
        Just table ->
          (state {markdownTable = Just (TableOpen table)}, [])
        Nothing -> flushThenRender state
    Nothing ->
      case classifyLine line of
        FenceLine fence language ->
          ( state
              { markdownFence = Just fence
              , markdownFenceLanguage = language
              , markdownFenceLines = []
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
    Just _ ->
      let codeLines = reverse (markdownFenceLines state)
          renderedLines = highlightCode (contextColours context) (markdownFenceLanguage state) codeLines
       in ( state
              { markdownFence = Nothing
              , markdownFenceLanguage = ""
              , markdownFenceLines = []
              }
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
  Ansi.styleCode (coloursDelimiter (contextColours context))
    ++ sanitize line
    ++ Ansi.styleCode Ansi.normalIntensity
    ++ restoreForeground (contextBase context)

headingLevel :: String -> Maybe Int
headingLevel line =
  case dropWhile (== ' ') line of
    hashes@('#' : _) ->
      let (headingHashes, rest) = span (== '#') hashes
       in if spaceFollows rest
            then Just (min 6 (length headingHashes))
            else Nothing
    _ -> Nothing

isHorizontalRule :: String -> Bool
isHorizontalRule line =
  let compact = filter (not . isSpace) line
   in length compact >= 3 && all isRuleCharacter compact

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
    ++ restoreForeground (contextBase context)
    ++ highlightInline context rest


-- * Tables

isTableBodyRow :: String -> Bool
isTableBodyRow line =
  not (null (trim line)) && hasUnescapedPipe line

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
          , tableRows = []
          , tableSourceLines = [headerLine, delimiterLine]
          }
    else Nothing

appendTableRow :: String -> TableBuffer -> TableBuffer
appendTableRow line table =
  case parseTableRow line of
    Nothing -> table
    Just cells ->
      table
        { tableRows =
            tableRows table
              ++ [normalizeRow (length (tableAlignments table)) cells]
        , tableSourceLines = tableSourceLines table ++ [line]
        }

parseTableRow :: String -> Maybe [String]
parseTableRow line
  | not (hasUnescapedPipe line) = Nothing
  | otherwise =
      let text = trim line
          cells = splitOnPipes text
          withoutLeading = if startsWithPipe text then drop 1 cells else cells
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
        (tableSourceLines table)
    Just widths ->
      let headerChunks = wrapCells widths (tableHeaderCells table)
          bodyChunks =
            [ wrapCells widths (normalizeRow columnCount row)
            | row <- tableRows table
            ]
          headerLines =
            renderPhysicalRows
              context
              widths
              HeaderCell
              (tableAlignments table)
              headerChunks
          separator = renderSeparator context widths
          bodyLines =
            concatMap
              (renderPhysicalRows context widths BodyCell (tableAlignments table))
              bodyChunks
       in headerLines ++ [separator] ++ bodyLines
  where
    base = contextBase context
    columnCount = length (tableAlignments table)

renderPhysicalRows
  :: MarkdownContext
  -> [Int]
  -> CellRole
  -> [Alignment]
  -> [[String]]
  -> [String]
renderPhysicalRows context widths role alignments chunks =
  [ renderOutput base (renderRow (chunksAt index))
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

renderCell :: MarkdownContext -> CellRole -> Alignment -> Int -> String -> String
renderCell context role alignment width raw =
  replicate leftPadding ' '
    ++ startStyle
    ++ highlightInline context raw
    ++ endStyle
    ++ replicate rightPadding ' '
  where
    base = contextBase context
    colours = contextColours context
    missing = max 0 (width - displayWidth raw)
    (leftPadding, rightPadding) =
      case alignment of
        AlignLeft -> (0, missing)
        AlignRight -> (missing, 0)
        AlignCenter -> (missing `div` 2, missing - missing `div` 2)
    (startStyle, endStyle) =
      case role of
        HeaderCell ->
          ( Ansi.styleCode (coloursBold colours)
          , boldOff base
          )
        BodyCell -> ("", restoreForeground base)

renderPipe :: MarkdownContext -> String
renderPipe context =
  Ansi.styleCode (coloursRule (contextColours context))
    ++ "|"
    ++ endRuleStyle (contextBase context)

renderSeparator :: MarkdownContext -> [Int] -> String
renderSeparator context widths =
  renderOutput base $
    pipe
      ++ concat
        [ " "
            ++ Ansi.styleCode (coloursRule colours)
            ++ replicate width '-'
            ++ endRuleStyle base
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
endRuleStyle :: String -> String
endRuleStyle base =
  Ansi.styleCode Ansi.normalIntensity ++ restoreForeground base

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
    columns = transpose (tableHeaderCells table : tableRows table)
    naturalWidths =
      map
        (max minTableColumnWidth . maximum . map (displayWidth . tableCellText))
        columns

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
          case maximum current of
            widest
              | widest > minTableColumnWidth ->
                  case elemIndex widest current of
                    Just index -> shrink (total - 1) (decrementAt index current)
                    Nothing -> current
              | otherwise -> current
    decrementAt index values =
      take index values
        ++ (values !! index - 1) : drop (index + 1) values

wrapCell :: Int -> String -> [String]
wrapCell width text
  | width <= 0 = [text]
  | null text = [""]
  | otherwise = go [] [] 0 text
  where
    go wrapped current used input =
      case input of
        [] -> reverse (reverse current : wrapped)
        character : rest ->
          let characterWidth = charDisplayWidth character
           in if characterWidth > 0
                && used + characterWidth > width
                && not (null current)
                then go (reverse current : wrapped) [] 0 input
                else
                  go
                    wrapped
                    (character : current)
                    (used + characterWidth)
                    rest

displayWidth :: String -> Int
displayWidth = sum . map charDisplayWidth

charDisplayWidth :: Char -> Int
charDisplayWidth character
  | isZeroWidthCharacter character = 0
  | isWideCharacter character = 2
  | otherwise = 1

isZeroWidthCharacter :: Char -> Bool
isZeroWidthCharacter character =
  generalCategory character `elem` combiningCategories
    || any (inRange code) zeroWidthRanges
  where
    code = fromEnum character
    combiningCategories =
      [NonSpacingMark, EnclosingMark, SpacingCombiningMark, Format]

zeroWidthRanges :: [(Int, Int)]
zeroWidthRanges =
  [ (0xFE00, 0xFE0F) -- variation selectors
  , (0xE0100, 0xE01EF) -- variation selectors supplement
  , (0x1F3FB, 0x1F3FF) -- emoji skin-tone modifiers
  ]

-- | East Asian wide and fullwidth ranges, plus emoji. Regional indicators are
-- left narrow because a flag is two of them and should occupy two cells.
isWideCharacter :: Char -> Bool
isWideCharacter character =
  any (inRange code) wideRanges
    && not (inRange code (0x1F1E6, 0x1F1FF))
  where
    code = fromEnum character

wideRanges :: [(Int, Int)]
wideRanges =
  [ (0x1100, 0x115F) -- Hangul Jamo
  , (0x2329, 0x232A) -- angle brackets
  , (0x2E80, 0xA4CF) -- CJK radicals through Yi
  , (0xAC00, 0xD7A3) -- Hangul syllables
  , (0xF900, 0xFAFF) -- CJK compatibility ideographs
  , (0xFE10, 0xFE19) -- vertical forms
  , (0xFE30, 0xFE6F) -- CJK compatibility forms
  , (0xFF00, 0xFF60) -- fullwidth forms
  , (0xFFE0, 0xFFE6) -- fullwidth signs
  , (0x16FE0, 0x18AFF) -- Tangut and Khitan
  , (0x1B000, 0x1B2FF) -- Kana supplement
  , (0x1F000, 0x1FAFF) -- emoji and enclosed ideographs
  , (0x20000, 0x3FFFD) -- CJK extensions
  ]

inRange :: Int -> (Int, Int) -> Bool
inRange code (low, high) = code >= low && code <= high

trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace

fenceStart :: String -> Maybe (Fence, String)
fenceStart line =
  case dropWhile (== ' ') line of
    character : _
      | character == '`' || character == '~' ->
          let (run, afterRun) = span (== character) (dropWhile (== ' ') line)
              language =
                normalizeLanguage
                  (takeWhile (not . isSpace) (dropWhile isSpace afterRun))
           in if length run >= 3
                then Just (Fence character (length run), language)
                else Nothing
    _ -> Nothing

normalizeLanguage :: String -> String
normalizeLanguage value =
  let inner =
        case value of
          '{' : rest -> takeWhile (/= '}') rest
          _ -> value
      firstWord = takeWhile (not . isSpace) inner
   in dropWhile (== '.') firstWord

isFenceClose :: Fence -> String -> Bool
isFenceClose fence line =
  let (run, rest) = span (== fenceCharacter fence) (dropWhile (== ' ') line)
   in length run >= fenceLength fence && all isSpace rest

highlightCode :: MarkdownColours -> String -> [String] -> [String]
highlightCode _ _ [] = []
highlightCode colours language codeLines =
  case highlightLines styledCodeStyle language codeLines of
    Just rendered | not (null rendered) -> rendered
    _ -> fallback
  where
    styledCodeStyle = dimCodeStyle (coloursScale colours) codeStyle
    fallback = map (styled (coloursCode colours)) codeLines

highlightInline :: MarkdownContext -> String -> String
highlightInline context = go
  where
    base = contextBase context
    colours = contextColours context
    restore = restoreForeground base
    codeColour = Ansi.styleCode (coloursCode colours)
    boldColour = Ansi.styleCode (coloursBold colours)
    italicColour = Ansi.styleCode (coloursItalic colours)
    linkColour = Ansi.styleCode (coloursLink colours)
    latexStyle = dimCodeStyle (coloursScale colours) codeStyle
    delimiterColour = Ansi.styleCode (coloursDelimiter colours)

    go input
      | Just (snippet, after) <- inlineLatex input =
          latexSnippetText snippet ++ restore ++ go after
    go [] = ""
    go ('`' : rest) =
      case break (== '`') rest of
        (code, '`' : after) ->
          faintMarkup "`"
            ++ codeColour
            ++ sanitize code
            ++ faintMarkup "`"
            ++ restore
            ++ go after
        _ -> '`' : go rest
    go ('*' : '*' : rest) =
      emphasis "**" boldColour (boldOff base) rest
    go ('_' : '_' : rest) =
      emphasis "__" boldColour (boldOff base) rest
    go ('~' : '~' : rest) =
      emphasis "~~" Ansi.strikeCode Ansi.noStrikeCode rest
    go ('*' : rest) =
      emphasis "*" italicColour (italicOff base) rest
    go ('_' : rest) =
      emphasis "_" italicColour (italicOff base) rest
    go ('[' : rest) =
      case break (== ']') rest of
        (text, ']' : '(' : after) ->
          case break (== ')') after of
            (url, ')' : more) ->
              faintMarkup "["
                ++ linkColour
                ++ sanitize text
                ++ faintMarkup "]("
                ++ linkColour
                ++ sanitize url
                ++ faintMarkup ")"
                ++ linkOff base
                ++ go more
            _ -> '[' : go rest
        _ -> '[' : go rest
    go ('\\' : character : rest) =
      '\\' : sanitizeChar character : go rest
    go (character : rest) =
      sanitizeChar character : go rest

    emphasis delimiter start end rest =
      case breakOn delimiter rest of
        Just (body, after) ->
          start
            ++ faintMarkup delimiter
            ++ start
            ++ sanitize body
            ++ faintMarkup delimiter
            ++ end
            ++ go after
        Nothing -> delimiter ++ go rest

    -- | Draw a piece of markup in the faint foreground and drop back to normal
    -- intensity, so the highlighted content after it keeps its own colours.
    faintMarkup value =
      delimiterColour ++ value ++ Ansi.styleCode Ansi.normalIntensity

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
      case break (== '`') rest of
        (code, '`' : after) ->
          go (reverse ('`' : code ++ "`") ++ prefix) after
        _ -> Nothing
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

-- | Rendering context: the base colour for subordinate text and the palette to
-- use. Dim output gets a base colour and a dimmed accent palette.
data MarkdownContext = MarkdownContext
  { contextBase :: String
  , contextColours :: MarkdownColours
  }

contextFor :: MarkdownFlavor -> MarkdownContext
contextFor NormalMarkdown = MarkdownContext "" normalColours
contextFor (DimMarkdown base) = MarkdownContext base dimColours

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
    , coloursScale = factor
    }

boldOff :: String -> String
boldOff base = Ansi.styleCode Ansi.normalIntensity ++ restoreForeground base

italicOff :: String -> String
italicOff base = Ansi.styleCode Ansi.noItalic ++ restoreForeground base

linkOff :: String -> String
linkOff base = Ansi.styleCode Ansi.noUnderline ++ restoreForeground base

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
