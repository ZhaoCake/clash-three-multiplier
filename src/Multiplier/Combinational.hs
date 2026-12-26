module Multiplier.Combinational where

import Clash.Prelude
import Multiplier.Spec

mulComb
  :: Signal dom Operand
  -> Signal dom Operand
  -> Signal dom Product
mulComb a b = mulSpec <$> a <*> b

topEntity
  :: Signal System Operand
  -> Signal System Operand
  -> Signal System Product
topEntity = mulComb
