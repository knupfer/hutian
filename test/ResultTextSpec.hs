{-# LANGUAGE OverloadedStrings #-}

module ResultTextSpec (tests) where

import qualified Data.ByteString.Char8 as BS8
import Data.List (dropWhileEnd, isInfixOf)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))
import Hutian.Tool.ResultText (limitResultText, limitResultTextRetained)
import Test.Tasty
import Test.Tasty.HUnit
import TestSupport (withTemporaryDirectory)

tests :: TestTree
tests =
  testGroup
    "tool result text"
    [ testCase "a result within the budget passes through" $
        withTemporaryDirectory "hutian-result" $ \directory -> do
          (text, truncated) <- limitResultText directory 1024 "small"
          text @?= "small"
          truncated @?= False
          doesDirectoryExist (directory </> "tool-outputs") >>= (@?= False)
    , testCase "a large result keeps head and tail and names its file" $
        withTemporaryDirectory "hutian-result" $ \directory -> do
          let full = replicate 500 'a' ++ "MIDDLE" ++ replicate 500 'z'
          (text, truncated) <- limitResultText directory 100 full
          truncated @?= True
          assertBool "head kept" (take 10 text == replicate 10 'a')
          assertBool "tail kept" (drop (length text - 10) text == replicate 10 'z')
          assertBool
            "marker names the excerpt"
            ("showing the first 25 and last 75 bytes" `isInfixOf` text)
          path <- outputPath text
          doesFileExist path >>= (@?= True)
          BS8.readFile path >>= (@?= BS8.pack full)
    , testCase "a retained capture says the file holds the retained text" $
        withTemporaryDirectory "hutian-result" $ \directory -> do
          let full = replicate 500 'a' ++ replicate 500 'z'
          (text, truncated) <- limitResultTextRetained directory 100 full
          truncated @?= True
          assertBool
            "marker names the retained output"
            ("retained output: " `isInfixOf` text)
          path <- outputPathFor "retained" text
          doesFileExist path >>= (@?= True)
    , testCase "cutting a multibyte result still produces text" $
        withTemporaryDirectory "hutian-result" $ \directory -> do
          let full =
                replicate 10 'x'
                  ++ replicate 100 'λ'
                  ++ replicate 10 'y'
          (text, truncated) <- limitResultText directory 50 full
          truncated @?= True
          assertBool "the excerpt is text" (not (null text))
          assertBool "the marker is present" ("[output truncated:" `isInfixOf` text)
    , testCase "a truncation boundary never splits a UTF-8 character" $
        withTemporaryDirectory "hutian-result" $ \directory -> do
          let full = replicate 100 '🚀' ++ "x"
          (text, truncated) <- limitResultText directory 53 full
          truncated @?= True
          assertBool "the excerpt keeps multibyte text" ('🚀' `elem` text)
          assertBool
            "the excerpt contains no replacement characters"
            ('\xfffd' `notElem` text)
    ]
  where
    outputPath = outputPathFor "complete"

    outputPathFor completeness text =
      case [line | line <- lines text, (completeness ++ " output: ") `isInfixOf` line] of
        markerLine : _ ->
          case reverse (words markerLine) of
            word : _ -> pure (dropWhileEnd (== ']') word)
            [] -> assertFailure "the marker has no path word"
        [] -> assertFailure ("no " ++ completeness ++ "-output path in " ++ text)
