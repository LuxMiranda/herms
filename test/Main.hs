module Main (main) where

import qualified Find.Tests
import qualified ReadConfig.Tests
import qualified Test.Tasty as T
import qualified Types.Tests
import qualified UnitConversions.Tests
import qualified Utils.Tests

main :: IO ()
main =
  T.defaultMain $
    T.testGroup
      "Tests"
      [ Find.Tests.tests,
        ReadConfig.Tests.tests,
        Types.Tests.tests,
        Utils.Tests.tests,
        UnitConversions.Tests.test
      ]
