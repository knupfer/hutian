-- | The package version used when identifying Hutian to other services. The
-- cabal file remains the source of truth; the test suite checks this value
-- against Cabal's generated @Paths_hutian_shell@ module.
module Hutian.Version (hutianVersion) where

hutianVersion :: String
hutianVersion = "0.12.0.1"
