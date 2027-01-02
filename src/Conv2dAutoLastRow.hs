module Conv2dAutoLastRow where

import Clash.Prelude
import Conv2dPipeline (conv2dPipeline)
import Data.Proxy (Proxy (..))

conv2dAutoLastRow ::
    forall kSize imgWidth imgHeight dom.
    ( KnownNat kSize
    , KnownNat imgWidth
    , KnownNat imgHeight
    , 3 <= kSize
    , kSize <= imgHeight
    , HiddenClockResetEnable dom
    ) =>
    Proxy imgWidth ->
    Proxy imgHeight ->
    -- Input: (weights, shift_i, valid_i, data_i)
    Signal dom (Vec kSize (Vec kSize (Signed 8)), Unsigned 4, Bool, Unsigned 8) ->
    -- Output: (valid_o, data_o, last_row_o)
    Signal dom (Bool, Unsigned 8, Bool)
conv2dAutoLastRow proxyIW proxyIH input =
    conv2dPipeline proxyIW proxyIH inputWithLastRowFlag
  where
    inputWithLastRowFlag = addLastRowFlag proxyIW input

addLastRowFlag ::
    forall kSize imgWidth dom.
    ( KnownNat kSize
    , 3 <= kSize
    , KnownNat imgWidth
    , HiddenClockResetEnable dom
    ) =>
    Proxy imgWidth ->
    Signal dom (Vec kSize (Vec kSize (Signed 8)), Unsigned 4, Bool, Unsigned 8) ->
    Signal
        dom
        (Vec kSize (Vec kSize (Signed 8)), Unsigned 4, Bool, Unsigned 8, Bool)
addLastRowFlag _ inp = mealy helper (0 :: Index imgWidth) inp
  where
    helper curIndex (weights, shift_i, valid_i, data_i) =
        (nextIndex, (weights, shift_i, valid_i, data_i, last_row_o))
      where
        (nextIndex, last_row_o) = case valid_i of
            False -> (curIndex, False)
            True -> (satAdd SatWrap curIndex 1, curIndex == maxBound)
