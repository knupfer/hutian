-- | Bound what a tool result contributes to the model context. A large result
-- is replaced by a head and tail excerpt plus a marker naming a file that holds
-- the complete text, so the model can inspect the rest with the shell tool.
module Hutian.Tool.ResultText
  ( defaultMaxToolResultBytes
  , limitResultText
  , limitResultTextRetained
  ) where

import Control.Exception (IOException, catch, finally)
import Data.Bits ((.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word8)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode)

-- | The default byte budget for one model-visible tool result.
defaultMaxToolResultBytes :: Int
defaultMaxToolResultBytes = 8 * 1024

-- | Cap a tool result for the model and display. Returns the text to use and
-- whether it was truncated. A truncated result keeps the first quarter and the
-- last three quarters of the budget as an excerpt, and the retained text is
-- written to a file under the given session directory. The marker line that
-- names the file is not counted against the budget.
limitResultText :: FilePath -> Int -> String -> IO (String, Bool)
limitResultText = limitResultTextWith "complete"

-- | Like 'limitResultText', for an earlier capture that already dropped bytes.
-- The marker says the saved file holds the retained text rather than the whole
-- command output.
limitResultTextRetained :: FilePath -> Int -> String -> IO (String, Bool)
limitResultTextRetained = limitResultTextWith "retained"

limitResultTextWith :: String -> FilePath -> Int -> String -> IO (String, Bool)
limitResultTextWith completeness directory limit text
  | limit <= 0 = pure (text, False)
  | total <= limit = pure (text, False)
  | otherwise = do
      written <- writeFullOutput directory bytes
      let headBudget = limit `div` 4
          tailBudget = limit - headBudget
          headBytes = utf8Head headBudget bytes
          tailBytes = utf8Tail tailBudget bytes
          excerpt =
            decode headBytes
              ++ marker
                completeness
                total
                (BS.length headBytes)
                (BS.length tailBytes)
                written
              ++ decode tailBytes
      pure (excerpt, True)
  where
    bytes = TextEncoding.encodeUtf8 (Text.pack text)
    total = BS.length bytes

    decode = Text.unpack . TextEncoding.decodeUtf8With lenientDecode

-- | Keep at most the given number of bytes without ending in the middle of a
-- UTF-8 code point.
utf8Head :: Int -> BS.ByteString -> BS.ByteString
utf8Head budget bytes
  | BS.null prefix = prefix
  | start >= BS.length prefix = prefix
  | otherwise =
      case utf8Width (BS.index prefix start) of
        Just width
          | BS.length prefix - start < width -> BS.take start prefix
        _ -> prefix
  where
    prefix = BS.take budget bytes
    start = lastCharacterStart prefix

    lastCharacterStart value = go (BS.length value - 1)
      where
        go index
          | index <= 0 = 0
          | isContinuation (BS.index value index) = go (index - 1)
          | otherwise = index

-- | Drop leading continuation bytes so a suffix begins at a code point.
utf8Tail :: Int -> BS.ByteString -> BS.ByteString
utf8Tail budget bytes =
  BS.dropWhile isContinuation (BS.drop (BS.length bytes - budget) bytes)

isContinuation :: Word8 -> Bool
isContinuation byte = byte .&. 0xC0 == 0x80

utf8Width :: Word8 -> Maybe Int
utf8Width byte
  | byte < 0x80 = Just 1
  | byte >= 0xC2 && byte <= 0xDF = Just 2
  | byte >= 0xE0 && byte <= 0xEF = Just 3
  | byte >= 0xF0 && byte <= 0xF4 = Just 4
  | otherwise = Nothing

marker :: String -> Int -> Int -> Int -> Maybe FilePath -> String
marker completeness total headBytes tailBytes written =
  "\n[output truncated: "
    ++ show total
    ++ " bytes total, "
    ++ show omitted
    ++ " bytes omitted; showing the first "
    ++ show headBytes
    ++ " and last "
    ++ show tailBytes
    ++ " bytes; "
    ++ saved
    ++ "]\n"
  where
    omitted = total - headBytes - tailBytes
    saved =
      case written of
        Just path -> completeness ++ " output: " ++ path
        Nothing -> completeness ++ " output could not be saved"

-- | Write the whole result to a private file and return its path. A failed
-- write leaves the model with the excerpt rather than failing the tool.
writeFullOutput :: FilePath -> BS.ByteString -> IO (Maybe FilePath)
writeFullOutput directory bytes =
  ( do
      let outputDirectory = directory </> "tool-outputs"
      createDirectoryIfMissing True outputDirectory
      (path, handle) <- openBinaryTempFile outputDirectory "result-.txt"
      BS.hPut handle bytes `finally` hClose handle
      (setFileMode path (ownerReadMode .|. ownerWriteMode) >> pure (Just path))
        `catch` \(_ :: IOException) -> pure (Just path)
  )
    `catch` \(_ :: IOException) -> pure Nothing
