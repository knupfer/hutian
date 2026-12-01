-- | Tests for the bounded byte buffer shared by shell capture and job logs.
module BufferSpec (tests) where

import qualified Data.ByteString.Char8 as BS8
import Hutian.Buffer
  ( appendBoundedBytes
  , newBoundedBytes
  , readBoundedBytes
  )
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "buffer"
    [ testCase "small appends are retained in order" $ do
        buffer <- newBoundedBytes
        appendBoundedBytes 8 buffer (BS8.pack "abc")
        appendBoundedBytes 8 buffer (BS8.pack "def")
        actual <- readBoundedBytes buffer
        actual @?= (BS8.pack "abcdef", False)
    , testCase "a full buffer keeps its newest bytes" $ do
        buffer <- newBoundedBytes
        appendBoundedBytes 5 buffer (BS8.pack "abc")
        appendBoundedBytes 5 buffer (BS8.pack "def")
        actual <- readBoundedBytes buffer
        actual @?= (BS8.pack "bcdef", True)
    , testCase "a single oversized chunk keeps its tail" $ do
        buffer <- newBoundedBytes
        appendBoundedBytes 5 buffer (BS8.pack "abcdefgh")
        actual <- readBoundedBytes buffer
        actual @?= (BS8.pack "defgh", True)
    , testCase "whole old chunks are dropped before the boundary is trimmed" $ do
        buffer <- newBoundedBytes
        appendBoundedBytes 5 buffer (BS8.pack "abc")
        appendBoundedBytes 5 buffer (BS8.pack "def")
        appendBoundedBytes 5 buffer (BS8.pack "ghi")
        actual <- readBoundedBytes buffer
        actual @?= (BS8.pack "efghi", True)
    , testCase "a truncated buffer stays truncated when more data arrives" $ do
        buffer <- newBoundedBytes
        appendBoundedBytes 3 buffer (BS8.pack "abcd")
        appendBoundedBytes 3 buffer (BS8.pack "e")
        actual <- readBoundedBytes buffer
        actual @?= (BS8.pack "cde", True)
    ]
