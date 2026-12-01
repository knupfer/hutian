-- | Per-session memoization of discovered tool catalogs. A subagent or result
-- handler discovers its MCP servers once per session, and concurrent first
-- calls share one discovery instead of initializing the servers again.
module Hutian.Tool.Catalog.Cache
  ( ToolCatalogCache
  , newToolCatalogCache
  , cachedToolCatalog
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Hutian.Tool.Catalog (ToolCatalog)

-- | One discovered catalog per key. The outer lock only guards the key table,
-- so different agents still discover their servers concurrently.
newtype ToolCatalogCache =
  ToolCatalogCache (MVar (Map.Map ByteString (MVar (Maybe ToolCatalog))))

newToolCatalogCache :: IO ToolCatalogCache
newToolCatalogCache = ToolCatalogCache <$> newMVar Map.empty

-- | Return the catalog cached under the key, discovering it once. The slot is
-- locked while the loader runs, so concurrent first calls for one key share a
-- single discovery. A loader exception leaves the slot empty for a later retry.
cachedToolCatalog :: ToolCatalogCache -> ByteString -> IO ToolCatalog -> IO ToolCatalog
cachedToolCatalog (ToolCatalogCache cache) key load = do
  slot <-
    modifyMVar cache $ \catalogs ->
      case Map.lookup key catalogs of
        Just existing -> pure (catalogs, existing)
        Nothing -> do
          created <- newMVar Nothing
          pure (Map.insert key created catalogs, created)
  modifyMVar slot $ \cached ->
    case cached of
      Just catalog -> pure (cached, catalog)
      Nothing -> do
        catalog <- load
        pure (Just catalog, catalog)
