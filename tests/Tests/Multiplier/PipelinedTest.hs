module Tests.Multiplier.PipelinedTest where

import Clash.Prelude
import Multiplier.Spec

import qualified Multiplier.Pipelined as DUT

import Test.Tasty
import Test.Tasty.Hedgehog
import Test.Tasty.TH
import qualified Hedgehog as H

testInputs :: Vec 12 (Operand, Operand)
testInputs =
  (2, 3) :>
  (4, 5) :>
  (6, 7) :>
  (8, 9) :>
  (10, 11) :>
  (12, 13) :>
  (14, 15) :>
  (16, 17) :>
  (18, 19) :>
  (20, 21) :>
  (22, 23) :>
  (24, 25) :>
  Nil

stimuli :: Signal System (Operand, Operand)
stimuli = fromList (toList testInputs)

inputA :: Signal System Operand
inputA = fst <$> stimuli

inputB :: Signal System Operand
inputB = snd <$> stimuli

expected :: Signal System Product
expected = mulSpec <$> inputA <*> inputB

actualSamples :: [Product]
actualSamples = sampleN @System 12 (DUT.mulPipe inputA inputB)

expectedSamples :: [Product]
expectedSamples =
  sampleN @System 12 $
    register 0 $
      register 0 $
        register 0 expected

prop_mulPipe :: H.Property
prop_mulPipe = H.property $ do
  actualSamples H.=== expectedSamples

mulPipeTests :: TestTree
mulPipeTests = $(testGroupGenerator)
