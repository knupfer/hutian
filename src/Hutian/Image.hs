{-# LANGUAGE OverloadedStrings #-}

-- | Image attachments and their wire form. Images enter a conversation from
-- the launcher, from the model's @view_image@ tool, from an MCP image content
-- block, or from a @webfetch@ response. Keeping the bytes here lets every
-- request replay the same attachment without re-reading a file that may have
-- changed or disappeared.
module Hutian.Image
  ( ImageAttachment (..)
  , defaultMaxImageBytes
  , maxImagesPerPrompt
  , maxImagesPerToolResult
  , imageAttachmentFromBase64
  , imageAttachmentFromBytes
  , imageDataUri
  , imageMarker
  , loadImageAttachmentNamed
  , supportedImageMime
  ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as BS8
import Data.Char (toLower)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import System.IO.Error (ioeGetErrorString)

-- | One image that the model should receive. The name is for diagnostics and
-- transcripts only; it is never sent as image data.
data ImageAttachment = ImageAttachment
  { imageAttachmentName :: String
  , imageAttachmentMime :: String
  , imageAttachmentBytes :: BS.ByteString
  }

instance Eq ImageAttachment where
  left == right =
    imageAttachmentName left == imageAttachmentName right
      && imageAttachmentMime left == imageAttachmentMime right
      && imageAttachmentBytes left == imageAttachmentBytes right

-- | Never show the payload: a transcript or test failure must not dump a
-- multi-megabyte base64 string.
instance Show ImageAttachment where
  show image =
    "ImageAttachment "
      ++ show (imageAttachmentName image)
      ++ " "
      ++ show (imageAttachmentMime image)
      ++ " ("
      ++ show (BS.length (imageAttachmentBytes image))
      ++ " bytes)"

-- | The largest image accepted from a file, MCP result, or web response.
defaultMaxImageBytes :: Int
defaultMaxImageBytes = 8 * 1024 * 1024

-- | The most images one batch prompt may attach.
maxImagesPerPrompt :: Int
maxImagesPerPrompt = 8

-- | The most images one tool result may attach.
maxImagesPerToolResult :: Int
maxImagesPerToolResult = 8

-- | Read one image from the sandbox filesystem. Synchronous failures become
-- messages; asynchronous cancellation keeps propagating. The first path is the
-- caller's label for diagnostics; the second is the path to read.
loadImageAttachmentNamed :: FilePath -> FilePath -> IO (Either String ImageAttachment)
loadImageAttachmentNamed name path = do
  -- Only IO failures become messages; asynchronous cancellation must keep
  -- propagating through the tool or batch turn.
  readResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  pure $ case readResult of
    Left exception ->
      Left ("could not read image " ++ path ++ ": " ++ ioeGetErrorString exception)
    Right bytes -> imageAttachmentFromBytes name bytes

-- | Build an attachment from raw bytes, using the file signature instead of a
-- caller-supplied content type.
imageAttachmentFromBytes :: String -> BS.ByteString -> Either String ImageAttachment
imageAttachmentFromBytes name bytes
  | BS.null bytes = Left ("image is empty: " ++ name)
  | BS.length bytes > defaultMaxImageBytes =
      Left
        ( "image is too large: "
            ++ name
            ++ " ("
            ++ show (BS.length bytes)
            ++ " bytes, limit "
            ++ show defaultMaxImageBytes
            ++ ")"
        )
  | otherwise =
      case imageMimeFromBytes bytes of
        Nothing ->
          Left
            ( "unsupported image format: "
                ++ name
                ++ " (expected PNG, JPEG, GIF, or WebP)"
            )
        Just mime -> Right (ImageAttachment name mime bytes)

-- | Decode an MCP or other base64 image payload. The declared MIME type is
-- checked against the one found in the bytes so a mislabelled payload is not
-- forwarded to the model.
imageAttachmentFromBase64 :: String -> String -> Text.Text -> Either String ImageAttachment
imageAttachmentFromBase64 name declaredMime payload
  | not (supportedImageMime declaredMime) =
      Left ("unsupported image MIME type: " ++ declaredMime)
  | otherwise =
      case Base64.decode (TextEncoding.encodeUtf8 payload) of
        Left message -> Left ("invalid base64 image data: " ++ message)
        Right bytes ->
          case imageAttachmentFromBytes name bytes of
            Left message -> Left message
            Right image
              | imageAttachmentMime image == normalizeMime declaredMime -> Right image
              | otherwise ->
                  Left
                    ( "image MIME type does not match its data: "
                        ++ declaredMime
                    )

-- | The OpenAI-compatible data URI used in @image_url@ content parts.
imageDataUri :: ImageAttachment -> String
imageDataUri image =
  "data:"
    ++ imageAttachmentMime image
    ++ ";base64,"
    ++ BS8.unpack (Base64.encode (imageAttachmentBytes image))

-- | A short, safe marker for tool text, terminals, and transcripts.
imageMarker :: ImageAttachment -> String
imageMarker image =
  "[image: "
    ++ imageAttachmentName image
    ++ " ("
    ++ imageAttachmentMime image
    ++ ", "
    ++ show (BS.length (imageAttachmentBytes image))
    ++ " bytes)]"

supportedImageMime :: String -> Bool
supportedImageMime mime =
  normalizeMime mime `elem` ["image/png", "image/jpeg", "image/gif", "image/webp"]

normalizeMime :: String -> String
normalizeMime mime =
  case map toLower (takeWhile (/= ';') mime) of
    "image/jpg" -> "image/jpeg"
    other -> other

imageMimeFromBytes :: BS.ByteString -> Maybe String
imageMimeFromBytes bytes
  | hasPrefix "\137PNG\r\n\26\n" = Just "image/png"
  | hasPrefix "\255\216\255" = Just "image/jpeg"
  | BS.take 6 bytes == "GIF87a" || BS.take 6 bytes == "GIF89a" = Just "image/gif"
  | BS.take 4 bytes == "RIFF" && BS.length bytes >= 12 && BS.take 4 (BS.drop 8 bytes) == "WEBP" =
      Just "image/webp"
  | otherwise = Nothing
  where
    hasPrefix prefix = BS.take (BS.length prefix) bytes == prefix
