module LineBuffer where

import Clash.Prelude
import Data.Proxy (Proxy)

{-
 lineBuffer is a circular buffer of length bufWidth.

 At any given time, it can either be written to or read from.
 Reads from and writes to the buffer occur at the address stored in the
 buffer's internal state. Initially this address is 0 and is incremented by 1
 on each read or write.

 The buffer has 4 inputs: valid_i, data_i, write_en, read_en
 And 3 outputs: valid_o, data_o, last_o

 If in the current clock cycle the flags valid_i and write_en are active,
 the value data_i is written to the buffer. In this case, valid_o is set
 to False in the next clock cycle.
 Otherwise, if the flags valid_i and read_en are active, then in the next
 clock cycle the value at the current address in the buffer is provided on
 output data_o with valid_o = True. In this case, data_i is ignored.
 That is, write has priority over read.
 In all other cases, valid_o = False in the next clock cycle.

 last_o = True, when the buffer outputs data at the highest address.
-}

data CtrlOut = CtrlOut {valid_o :: Bool, last_o :: Bool}
    deriving (NFDataX, Generic)

data LineBufState bufWidth = LineBufState
    { dataPtr :: Index bufWidth
    , ctrlOut :: CtrlOut
    }
    deriving (NFDataX, Generic)

lineBuffer ::
    forall bufWidth dom.
    (KnownNat bufWidth, HiddenClockResetEnable dom) =>
    (Proxy bufWidth) ->
    -- Input: (valid_i, data_i, write_en, read_en)
    Signal dom (Bool, Unsigned 8, Bool, Bool) ->
    -- Output: (valid_o, data_o, last_o)
    Signal dom (Bool, Unsigned 8, Bool)
lineBuffer _ inp = bundle (valid_o, data_o, last_o)
  where
    (valid_o, last_o, rdAddr, wrM) =
        unbundle
            $ mealy
                lineBufStep
                initState
                inp
    data_o = blockRam (repeat 0 :: Vec bufWidth (Unsigned 8)) rdAddr wrM

    initState =
        LineBufState
            { dataPtr = 0 :: Index bufWidth
            , ctrlOut = CtrlOut{valid_o = False, last_o = False}
            }

lineBufStep ::
    (KnownNat bufWidth) =>
    LineBufState bufWidth ->
    -- Input: (valid_i, data_i, write_en, read_en)
    (Bool, Unsigned 8, Bool, Bool) ->
    ( LineBufState bufWidth
    , -- Output:
      ( Bool -- valid_o from current state
      , Bool -- last_o from current state
      , Index bufWidth -- read address
      , Maybe (Index bufWidth, Unsigned 8) -- (write address, value to write)
      )
    )
lineBufStep curState (valid_i, data_i, write_en, read_en)
    | not valid_i = standardTransition
    | write_en =
        let
            nextState =
                LineBufState
                    { dataPtr = incPtr curPtr
                    , ctrlOut = CtrlOut{valid_o = False, last_o = False}
                    }
            rd_addr = undefined
            wr_maybe = Just (curPtr, data_i)
         in
            (nextState, (valid_o, last_o, rd_addr, wr_maybe))
    | read_en =
        let
            nextState =
                LineBufState
                    { dataPtr = incPtr curPtr
                    , ctrlOut = CtrlOut{valid_o = True, last_o = curPtr == maxBound}
                    }
            rd_addr = curPtr
            wr_maybe = Nothing
         in
            (nextState, (valid_o, last_o, rd_addr, wr_maybe))
    | otherwise = standardTransition
  where
    incPtr ptr = satAdd SatWrap ptr 1

    standardTransition =
        ( LineBufState
            { dataPtr = curPtr
            , ctrlOut = CtrlOut{valid_o = False, last_o = False}
            }
        , (valid_o, last_o, undefined, Nothing)
        )

    LineBufState curPtr (CtrlOut valid_o last_o) = curState
