-- | Bound what a tool result contributes to the model context. A large result
-- is replaced by a head and tail excerpt plus a marker naming a file that holds
-- the complete text, so the model can inspect the rest with the shell tool.
module Hutian.Tool.ResultText
  ( defaultMaxToolResultBytes
  , limitResultText
  ) where

import Control.Exception (IOException, catch, finally)
import Data.Bits ((.|.))
import qualified Data.ByteString as BS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Text.Encoding.Error (lenientDecode)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode)

-- | The default byte budget for one model-visible tool result.
defaultMaxToolResultBytes :: Int
defaultMaxToolResultBytes = 8 * 1024

-- | Cap a tool result for the model and display. Returns the text to use and
-- whether it was truncated. A truncated result keeps the first quarter and the
-- last three quarters of the budget as an excerpt, and its complete text is
-- written to a file under the given session directory. The marker line that
-- names the file is not counted against the budget.
limitResultText :: FilePath -> Int -> String -> IO (String, Bool)
limitResultText directory limit text
  | limit <= 0 = pure (text, False)
  | total <= limit = pure (text, False)
  | otherwise = do
      written <- writeFullOutput directory bytes
      let headBudget = limit `div` 4
          tailBudget = limit - headBudget
          headBytes = BS.take headBudget bytes
          tailBytes = BS.drop (total - tailBudget) bytes
          excerpt =
            decode headBytes
              ++ marker total headBudget tailBudget written
              ++ decode tailBytes
      pure (excerpt, True)
  where
    bytes = TextEncoding.encodeUtf8 (Text.pack text)
    total = BS.length bytes

    decode = Text.unpack . TextEncoding.decodeUtf8With lenientDecode

marker :: Int -> Int -> Int -> Maybe FilePath -> String
marker total headBudget tailBudget written =
  "\n[output truncated: "
    ++ show total
    ++ " bytes total, "
    ++ show omitted
    ++ " bytes omitted; showing the first "
    ++ show headBudget
    ++ " and last "
    ++ show tailBudget
    ++ " bytes; "
    ++ complete
    ++ "]\n"
  where
    omitted = total - headBudget - tailBudget
    complete =
      case written of
        Just path -> "complete output: " ++ path
        Nothing -> "complete output could not be saved"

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
