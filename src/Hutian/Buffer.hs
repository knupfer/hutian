{-@ LIQUID "--no-termination" @-}

-- | A bounded byte buffer that keeps the most recent bytes. Both the shell
-- capture path and running job logs use it so an unbounded producer cannot
-- exhaust memory. The buffer records whether anything was dropped, so callers
-- can report truncation instead of silently losing output.
module Hutian.Buffer
  ( BoundedBytes
  , newBoundedBytes
  , appendBoundedBytes
  , readBoundedBytes
  ) where

import Data.Foldable (toList)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.ByteString as BS
import Data.Sequence (Seq, ViewL (..), (<|), (|>))
import qualified Data.Sequence as Seq

-- | The latest bytes appended, capped at the limit supplied to
-- 'appendBoundedBytes'. The chunks are kept so appending does not copy the
-- retained payload until a caller reads it.
newtype BoundedBytes = BoundedBytes (IORef State)

data State = State
  { stateChunks :: Seq BS.ByteString
  , stateSize :: Int
  , stateTruncated :: Bool
  }

newBoundedBytes :: IO BoundedBytes
newBoundedBytes =
  BoundedBytes <$> newIORef (State Seq.empty 0 False)

-- | Append one chunk, dropping bytes from the front until the buffer holds at
-- most the given number of bytes. A limit of zero keeps no payload but still
-- records that output was discarded.
appendBoundedBytes :: Int -> BoundedBytes -> BS.ByteString -> IO ()
appendBoundedBytes limit (BoundedBytes ref) chunk =
  atomicModifyIORef' ref $ \state ->
    let chunks = stateChunks state |> chunk
        total = stateSize state + BS.length chunk
        (kept, keptSize, dropped) = trimTail limit chunks total
     in ( State kept keptSize (stateTruncated state || dropped)
        , ()
        )

-- | The retained bytes in order and whether any earlier bytes were dropped.
readBoundedBytes :: BoundedBytes -> IO (BS.ByteString, Bool)
readBoundedBytes (BoundedBytes ref) = do
  state <- readIORef ref
  pure (BS.concat (toList (stateChunks state)), stateTruncated state)

trimTail :: Int -> Seq BS.ByteString -> Int -> (Seq BS.ByteString, Int, Bool)
trimTail limit chunks total
  | total <= limit = (chunks, total, False)
  | otherwise = dropWholeChunks chunks total
  where
    dropWholeChunks current size =
      case Seq.viewl current of
        EmptyL -> (Seq.empty, 0, True)
        first :< rest
          | BS.length first == 0 ->
              dropWholeChunks rest size
          | size - BS.length first >= limit ->
              dropWholeChunks rest (size - BS.length first)
          | otherwise ->
              let excess = size - limit
               in (BS.drop excess first <| rest, limit, True)
