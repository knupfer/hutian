{-# LANGUAGE OverloadedStrings #-}

module CatalogCacheSpec (tests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
  ( newEmptyMVar
  , putMVar
  , readMVar
  , takeMVar
  , tryPutMVar
  )
import Control.Monad (void)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Hutian.Policy (ToolPolicy (..))
import Hutian.Tool.Catalog (ToolCatalog, toolCatalog)
import Hutian.Tool.Catalog.Cache (cachedToolCatalog, newToolCatalogCache)
import Hutian.Tool.Config (ToolConfig (..), defaultToolConfig)
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "tool catalog cache"
    [ testCase "a catalog is discovered once per key" $ do
        cache <- newToolCatalogCache
        calls <- newIORef (0 :: Int)
        firstResult <- cachedToolCatalog cache "cheap" (load calls allowed)
        secondResult <- cachedToolCatalog cache "cheap" (load calls denied)
        firstResult @?= allowed
        secondResult @?= allowed
        readIORef calls >>= (@?= 1)
    , testCase "different keys load independently" $ do
        cache <- newToolCatalogCache
        allowResult <- cachedToolCatalog cache "a" (pure allowed)
        denyResult <- cachedToolCatalog cache "b" (pure denied)
        allowResult @?= allowed
        denyResult @?= denied
    , testCase "concurrent first calls share one discovery" $ do
        cache <- newToolCatalogCache
        started <- newEmptyMVar
        release <- newEmptyMVar
        calls <- newIORef (0 :: Int)
        results <- newEmptyMVar
        let slowLoad = do
              atomicModifyIORef' calls (\count -> (count + 1, ()))
              void (tryPutMVar started ())
              readMVar release
              pure allowed
        _ <- forkIO $ cachedToolCatalog cache "cheap" slowLoad >>= putMVar results
        readMVar started
        _ <- forkIO $ cachedToolCatalog cache "cheap" slowLoad >>= putMVar results
        -- Give the second call time to reach the cache while the first loader
        -- is still blocked, so a second discovery would show up in the count.
        threadDelay 20000
        putMVar release ()
        _ <- takeMVar results
        _ <- takeMVar results
        readIORef calls >>= (@?= 1)
    ]

load :: IORef Int -> ToolCatalog -> IO ToolCatalog
load calls catalog = do
  atomicModifyIORef' calls (\count -> (count + 1, ()))
  pure catalog

allowed :: ToolCatalog
allowed = toolCatalog (defaultToolConfig {toolShell = ToolAllow})

denied :: ToolCatalog
denied = toolCatalog (defaultToolConfig {toolShell = ToolDeny})
