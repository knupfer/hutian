module WebSpec (tests) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Hutian.Image (ImageAttachment (..))
import Hutian.Web (FetchResult (..), fetchImage, fetchResultText, fetchUrl)
import Test.Tasty
import Test.Tasty.HUnit
import TestSupport (testHttpClient, withStaticHttpServer)

tests :: TestTree
tests =
  testGroup
    "web"
    [ testCase "a fetched response reports its status and content type" $
        fetchResultText (FetchResult 200 "text/html" "hello" Nothing)
          @?= "HTTP 200 (text/html)\n\nhello\n"
    , testCase "a missing content type leaves only the status" $
        fetchResultText (FetchResult 404 "" "not found" Nothing)
          @?= "HTTP 404\n\nnot found\n"
    , testCase "an existing trailing newline is preserved once" $
        fetchResultText (FetchResult 200 "text/plain" "hello\n" Nothing)
          @?= "HTTP 200 (text/plain)\n\nhello\n"
    , testCase "an attached image replaces the response body" $
        fetchResultText
          ( FetchResult
              200
              "image/png"
              ""
              (Just (ImageAttachment "https://example.test/a.png" "image/png" (BS.pack [0x89])))
          )
          @?= "HTTP 200 (image/png)\n\n[image: https://example.test/a.png (image/png, 1 bytes)]\n"
    , testCase "fetchUrl decodes an image response into an attachment" $
        withStaticHttpServer (httpResponse "image/png" pngBytes) $ \url -> do
          result <- fetchUrl testHttpClient url
          case result of
            Left message -> assertFailure message
            Right fetched -> do
              fetchStatus fetched @?= 200
              fetchContentType fetched @?= "image/png"
              case fetchImage fetched of
                Just image -> do
                  imageAttachmentMime image @?= "image/png"
                  imageAttachmentBytes image @?= pngBytes
                Nothing -> assertFailure "expected an image attachment"
    ]

pngBytes :: BS.ByteString
pngBytes = BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A]

httpResponse :: String -> BS.ByteString -> BS.ByteString
httpResponse contentType body =
  BS8.pack
    ( "HTTP/1.1 200 OK\r\n"
        ++ "Content-Type: "
        ++ contentType
        ++ "\r\nContent-Length: "
        ++ show (BS.length body)
        ++ "\r\nConnection: close\r\n\r\n"
    )
    <> body
