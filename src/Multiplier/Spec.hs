module Multiplier.Spec
  ( Operand
  , Product
  , mulSpec
  ) where

import Clash.Prelude

type Operand = Unsigned 8
type Product = Unsigned 16

mulSpec :: Operand -> Operand -> Product
mulSpec a b = resize a * resize b
-- 不能先a*b再resize,否则就会因为8位而先溢出了

