-- | Fenced code block and heading syntax shared by the Markdown renderer and
-- the transcript renderer. Both used to parse these constructs independently,
-- which let the two disagree about indentation.
module Hutian.Fence
  ( Fence
  , fenceStart
  , isFenceClose
  , headingLevel
  , shiftMarkdownHeadings
  ) where

import Data.Char (isSpace)

-- | The marker that opened a fenced code block.
data Fence = Fence
  { fenceCharacter :: Char
  , fenceLength :: Int
  }
  deriving stock (Eq, Show)

-- | An opening fence is up to three spaces followed by at least three backticks
-- or tildes, optionally followed by an info string. Return the fence and its
-- normalized language.
fenceStart :: String -> Maybe (Fence, String)
fenceStart line =
  case indentedUpToThree line of
    Nothing -> Nothing
    Just (_, rest) ->
      case rest of
        character : _
          | character == '`' || character == '~' ->
              let (run, afterRun) = span (== character) rest
                  language =
                    normalizeLanguage
                      (takeWhile (not . isSpace) (dropWhile isSpace afterRun))
               in if length run >= 3
                    then Just (Fence character (length run), language)
                    else Nothing
        _ -> Nothing

-- | A closing fence has at most three leading spaces, a run at least as long as
-- the opening marker, and nothing but whitespace after it.
isFenceClose :: Fence -> String -> Bool
isFenceClose fence line =
  case indentedUpToThree line of
    Nothing -> False
    Just (_, rest) ->
      let (run, after) = span (== fenceCharacter fence) rest
       in length run >= fenceLength fence && all isSpace after

-- | Reduce an info string to a lexer name: @{.haskell}@, @.haskell@ and
-- @haskell@ all become @haskell@.
normalizeLanguage :: String -> String
normalizeLanguage value =
  let inner =
        case value of
          '{' : rest -> takeWhile (/= '}') rest
          _ -> value
      firstWord = takeWhile (not . isSpace) inner
   in dropWhile (== '.') firstWord

-- | The level of an ATX heading, if the line is one. Headings are indented by at
-- most three spaces, have one to six hashes, and are followed by a space or the
-- end of the line.
headingLevel :: String -> Maybe Int
headingLevel line = headingHashes <$> splitHeading line

-- | Shift top-level ATX headings outside fenced code blocks. Setext headings and
-- headings nested in blockquotes or lists are left unchanged. Headings at level
-- six stay at level six because Markdown has no level seven.
shiftMarkdownHeadings :: Int -> String -> String
shiftMarkdownHeadings amount = unlines . go Nothing . lines
  where
    go _ [] = []
    go fence (line : rest) =
      case fence of
        Just marker ->
          line
            : go
              ( if isFenceClose marker line
                  then Nothing
                  else Just marker
              )
              rest
        Nothing ->
          case fenceStart line of
            Just (marker, _) -> line : go (Just marker) rest
            Nothing -> shiftLine amount line : go Nothing rest

data Heading = Heading
  { headingIndent :: String
  , headingHashes :: Int
  , headingRest :: String
  }

splitHeading :: String -> Maybe Heading
splitHeading line = do
  (spaces, rest) <- indentedUpToThree line
  let (hashes, after) = span (== '#') rest
      blankAfter = null after || take 1 after == " "
  if not (null hashes) && length hashes <= 6 && blankAfter
    then
      Just
        Heading
          { headingIndent = spaces
          , headingHashes = length hashes
          , headingRest = after
          }
    else Nothing

shiftLine :: Int -> String -> String
shiftLine amount line =
  case splitHeading line of
    Nothing -> line
    Just heading ->
      headingIndent heading
        ++ replicate (headingHashes heading) '#'
        ++ replicate (min amount (6 - headingHashes heading)) '#'
        ++ headingRest heading

-- | Split off at most three leading spaces. Four or more means indented code,
-- which neither renderer supports, so the line is not a fence or heading.
indentedUpToThree :: String -> Maybe (String, String)
indentedUpToThree line =
  let (spaces, rest) = span (== ' ') line
   in if length spaces <= 3
        then Just (spaces, rest)
        else Nothing
