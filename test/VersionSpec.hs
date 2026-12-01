module VersionSpec (tests) where

import Data.Version (showVersion)
import Hutian.Version (hutianVersion)
import qualified Paths_hutian_shell as Paths
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "version"
    [ testCase "the client version matches the package version" $
        hutianVersion @?= showVersion Paths.version
    ]
