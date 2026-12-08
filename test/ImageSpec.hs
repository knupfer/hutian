{-# LANGUAGE OverloadedStrings #-}

module ImageSpec (tests) where

import qualified Data.ByteString as BS
import qualified Data.Text as Text
import Hutian.Image
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "image"
    [ testCase "PNG, JPEG, GIF, and WebP signatures are recognized" $ do
        mimeOf png @?= Right "image/png"
        mimeOf jpeg @?= Right "image/jpeg"
        mimeOf gif @?= Right "image/gif"
        mimeOf webp @?= Right "image/webp"
    , testCase "unknown bytes are rejected" $
        imageAttachmentFromBytes "notes.txt" "plain text"
          @?= Left "unsupported image format: notes.txt (expected PNG, JPEG, GIF, or WebP)"
    , testCase "an empty image is rejected" $
        imageAttachmentFromBytes "empty.png" BS.empty
          @?= Left "image is empty: empty.png"
    , testCase "base64 data becomes an attachment and a data URI" $
        case imageAttachmentFromBase64 "mcp" "image/png" "iVBORw0KGgo=" of
          Left message -> assertFailure message
          Right image -> do
            imageAttachmentMime image @?= "image/png"
            imageAttachmentBytes image @?= png
            imageDataUri image @?= "data:image/png;base64,iVBORw0KGgo="
    , testCase "a declared MIME type that disagrees with the bytes is rejected" $
        case imageAttachmentFromBase64 "mcp" "image/jpeg" "iVBORw0KGgo=" of
          Left message ->
            assertBool
              "expected a mismatch message"
              ("does not match" `isInfixOfText` message)
          Right _ -> assertFailure "expected the mismatched image to be rejected"
    ]
  where
    mimeOf bytes =
      fmap imageAttachmentMime (imageAttachmentFromBytes "test" bytes)
    png = BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]
    jpeg = BS.pack [0xFF, 0xD8, 0xFF]
    gif = BS.pack [0x47, 0x49, 0x46, 0x38, 0x39, 0x61]
    webp =
      BS.pack
        [ 0x52, 0x49, 0x46, 0x46
        , 0x00, 0x00, 0x00, 0x00
        , 0x57, 0x45, 0x42, 0x50
        ]

isInfixOfText :: String -> String -> Bool
isInfixOfText needle haystack = Text.isInfixOf (Text.pack needle) (Text.pack haystack)
