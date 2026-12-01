-- | One HTTP connection pool for a session. A single manager keeps TLS
-- handshakes and idle connections reusable across model turns, web fetches, and
-- MCP calls instead of rebuilding them for every request.
module Hutian.Http.Client
  ( HttpClient
  , httpManager
  , newHttpClient
  ) where

import Network.HTTP.Client (Manager, newManager)
import Network.HTTP.Client.TLS (tlsManagerSettings)

newtype HttpClient = HttpClient Manager

-- | The underlying manager for a concrete @http-client@ request.
httpManager :: HttpClient -> Manager
httpManager (HttpClient manager) = manager

newHttpClient :: IO HttpClient
newHttpClient = HttpClient <$> newManager tlsManagerSettings
