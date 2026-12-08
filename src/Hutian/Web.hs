{-# LANGUAGE OverloadedStrings #-}

-- | HTTP helpers for the model's webfetch tool. Fetching is IO; result
-- formatting is pure so it can be tested without a network.
module Hutian.Web
  ( FetchResult (..)
  , fetchResultText
  , fetchUrl
  ) where

import Control.Monad (join)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Hutian.Http.Body (readBodyAtMost)
import Hutian.Http.Client (HttpClient, httpManager)
import Hutian.Http.Error (trySync)
import Hutian.Image
  ( ImageAttachment
  , defaultMaxImageBytes
  , imageAttachmentFromBytes
  , imageMarker
  , supportedImageMime
  )
import Hutian.Json (decodeUtf8Lenient)
import Hutian.Render (trailingNewline)
import Hutian.Version (hutianVersion)
import Network.HTTP.Client
  ( Request (..)
  , Response (..)
  , brRead
  , parseRequest
  , responseTimeoutMicro
  , withResponse
  )
import Network.HTTP.Types.Header (hContentType)
import Network.HTTP.Types.Status (statusCode)
import System.Timeout (timeout)

-- | The useful parts of a fetched response.
data FetchResult = FetchResult
  { fetchStatus :: Int
  , fetchContentType :: String
  , fetchBody :: String
  , -- | An image response that can be attached to the model message.
    fetchImage :: Maybe ImageAttachment
  }
  deriving stock (Eq, Show)

-- | Format a response as the text returned to the model. The status line makes
-- a non-success response explicit instead of looking like page content.
fetchResultText :: FetchResult -> String
fetchResultText result =
  trailingNewline $
    "HTTP "
      ++ show (fetchStatus result)
      ++ contentTypeSuffix
      ++ "\n\n"
      ++ body
  where
    body =
      case fetchImage result of
        Just image -> imageMarker image
        Nothing -> fetchBody result
    contentTypeSuffix
      | null (fetchContentType result) = ""
      | otherwise = " (" ++ fetchContentType result ++ ")"

-- | Fetch an @http@ or @https@ URL with a bounded response body.
fetchUrl :: HttpClient -> String -> IO (Either String FetchResult)
fetchUrl http url = do
  result <- trySync (fetch (httpManager http))
  pure (join result)
  where
    fetch manager = do
      initialRequest <- parseRequest url
      let request =
            initialRequest
              { method = "GET"
              , requestHeaders =
                  [ ("User-Agent", BS8.pack ("hutian/" ++ hutianVersion))
                  , ("Accept", "*/*")
                  ]
              , responseTimeout = responseTimeoutMicro webTimeoutMicros
              , redirectCount = 5
              , checkResponse = \_ _ -> pure ()
              }
      withResponse request manager $ \response -> do
        let contentType =
              maybe "" decodeHeader (lookup hContentType (responseHeaders response))
            imageResponse = supportedImageMime contentType
            bodyLimit
              | imageResponse = defaultMaxImageBytes + 1
              | otherwise = maxWebBody
        bodyResult <-
          timeout
            webTimeoutMicros
            (readBodyAtMost bodyLimit (brRead (responseBody response)))
        pure $ case bodyResult of
          Nothing -> Left "webfetch: response body timed out"
          Just body ->
            let image
                  | imageResponse =
                      either (const Nothing) Just (imageAttachmentFromBytes url body)
                  | otherwise = Nothing
                text
                  | imageResponse =
                      case image of
                        Just _ -> ""
                        Nothing -> "[image response could not be attached]"
                  | otherwise = decodeUtf8Lenient body
             in Right
                  FetchResult
                    { fetchStatus = statusCode (responseStatus response)
                    , fetchContentType = contentType
                    , fetchBody = text
                    , fetchImage = image
                    }

-- | Fetches should answer quickly; a stuck fetch must not hold an LLM turn
-- open indefinitely.
webTimeoutMicros :: Int
webTimeoutMicros = 30 * 1000 * 1000

-- | Bound what one web tool call can add to the conversation. The model gets a
-- useful prefix instead of an arbitrarily large page.
maxWebBody :: Int
maxWebBody = 256 * 1024

decodeHeader :: BS.ByteString -> String
decodeHeader = BS8.unpack
