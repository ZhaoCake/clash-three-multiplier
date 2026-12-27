import Prelude

import Test.Tasty

import qualified Tests.Multiplier.PipelinedTest

main :: IO ()
main = defaultMain $ testGroup "."
  [ Tests.Multiplier.PipelinedTest.mulPipeTests
  ]
