import Prelude

import Test.Tasty

import qualified Tests.Multiplier.Combinational

main :: IO ()
main = defaultMain $ testGroup "."
  [ Tests.Multiplier.Combinational.accumTests
  ]
