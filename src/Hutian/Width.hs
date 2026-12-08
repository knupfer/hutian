-- | Terminal display width for text that may contain wide (East Asian) or
-- zero-width characters. Markdown table layout and the prompt editor share one
-- implementation so a character cannot be one cell wide in one place and two
-- in another.
module Hutian.Width
  ( charDisplayWidth
  , displayWidth
  , takeWidth
  ) where

import Data.Char
  ( GeneralCategory (..)
  , generalCategory
  )

-- | The number of terminal cells a character occupies: two for East Asian wide
-- and emoji characters, zero for combining marks and variation selectors, and
-- one otherwise.
charDisplayWidth :: Char -> Int
charDisplayWidth character
  -- ASCII is the common case in prompts, tables, and captured output. Check it
  -- before the Unicode category and range scans; control characters were
  -- already one cell wide there, so the result is unchanged.
  | character < '\x80' = 1
  | isZeroWidthCharacter character = 0
  | isWideCharacter character = 2
  | otherwise = 1

-- | The number of terminal cells a string occupies.
displayWidth :: String -> Int
displayWidth = sum . map charDisplayWidth

-- | Split a string so that the first part occupies at most the given number of
-- cells. At least one character is always returned for a non-empty input, even
-- when that character is wider than the limit, so a caller always makes
-- progress. Zero-width marks stay with the character they modify.
takeWidth :: Int -> String -> (String, String)
takeWidth width = go [] 0
  where
    go current used input =
      case input of
        [] -> (reverse current, [])
        character : rest ->
          let characterWidth = charDisplayWidth character
           in if characterWidth > 0
                && used + characterWidth > width
                && not (null current)
                then (reverse current, input)
                else go (character : current) (used + characterWidth) rest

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
