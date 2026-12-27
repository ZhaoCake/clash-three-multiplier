module Multiplier.Pipelined where

import Clash.Prelude
import Multiplier.Spec

partialProducts
  :: Operand
  -> Operand
  -> Vec 8 Product -- 表示8个Product构成的定长向量。
partialProducts a b =
  map gen indicesI -- 把gen应用于IndicesI :: Vec 8 (Index 8)
 where
  gen :: Index 8 -> Product -- Index 9 取值范围为0～7的索引类型。
  gen i =
    if testBit b (fromIntegral i) -- testBit b idx, 判断b[idx]是否是1.
      then shiftL (resize a) (fromIntegral i) -- 是1的话，就将a扩展为16位并左移i
      else 0

-- 疑问：indicesI适用于生成索引向量。它并没有普通的值参数，它通过类型信息确定需要生成多少个索引。
-- map将映射提升到整个向量。

-- 接下来就是进行规约。
-- 我门需要进行加和，也就是需要分为两组。这使用unconcat，他将一个长向量拆分为若干等长向量。
reduce
  :: KnownNat n
  => Vec (n * 2) Product
  -> Vec n Product
reduce = map sum . unconcat d2

mulTree :: Operand -> Operand -> Product
mulTree a b =
  (head . reduce @1 . reduce @2 . reduce @4)
    (partialProducts a b)

mulPipe
  :: HiddenClockResetEnable dom
  => Signal dom Operand
  -> Signal dom Operand
  -> Signal dom Product
mulPipe a b =
  head <$> s
 where
  q = register (repeat 0) (reduce @4 <$> (partialProducts <$> a <*> b))
  r = register (repeat 0) (reduce @2 <$> q)
  s = register (repeat 0) (reduce @1 <$> r)
  
