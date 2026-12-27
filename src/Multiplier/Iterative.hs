module Multiplier.Iterative where

import Clash.Prelude
import Multiplier.Spec

type IterState =
  ( Product
  , Product
  , Operand
  , Unsigned 4
  , Bool
  )

-- A X Y count active
idleState :: IterState
idleState = (0,0,0,0,False)

mulIterT
  :: IterState
  -> Maybe (Operand, Operand)
  -> (IterState, Maybe Product)

mulIterT (acc, x, y, count, True) _ =
  if count == 7
    then (idleState, Just acc')
    else (state', Nothing)
  where
    acc' =
      if testBit y 0
        then acc + x
        else acc

    state' =
      (acc'
      , shiftL x 1
      , shiftR y 1
      , count + 1
      , True
      )

mulIterT (_,_,_,_,False) input =
  case input of
    Nothing ->
      (idleState, Nothing)
    Just (a, b) ->
      ((0, resize a, b, 0, True), Nothing)

mulIter
  :: HiddenClockResetEnable dom
  => Signal dom (Maybe (Operand, Operand))
  -> Signal dom (Maybe Product)

mulIter = mealy mulIterT idleState

topEntity
  :: HiddenClockResetEnable System
  => Signal System (Maybe (Operand, Operand))
  -> Signal System (Maybe Product)

topEntity = mulIter
