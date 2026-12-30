module SwitchFromBufs where

import Clash.Prelude
import Data.Proxy (Proxy)

{-
 Module selects kSize of the (kSize + 1) buffers, that currently output row
 data and forwards their outputs to the Conv1d modules.
 (At this time new row is written to the remaining buffer,
 this is controlled by the SwitchToBufs module).
 At the top and bottom borders of a frame, module also handles vertical
 padding by replicating the edge rows.
-}

data Stage n m = START_FRAME n | STANDARD m | END_FRAME n
    deriving (NFDataX, Generic)

data SwitchFromBufsState kSize imgHeight = SwitchFromBufsState
    { stage ::
        Stage
            -- Type for START_FRAME / END_FRAME
            -- Its maxBound is maximum number of rows to replace with
            -- the edge row on one side
            (Index (kSize `Div` 2 + 1))
            -- Type for STANDARD
            -- Its (maxBound + 1) is number of rows in the image that can be
            -- convolved without replacing their neighbours with fake rows
            (Index (imgHeight - (kSize - 1)))
    , startSlicePtr :: Index (kSize + 1)
    }
    deriving (NFDataX, Generic)

switchFromBufs ::
    forall kSize imgHeight dom.
    ( KnownNat kSize
    , KnownNat imgHeight
    , 3 <= kSize
    , kSize <= imgHeight
    , HiddenClockResetEnable dom
    ) =>
    Proxy imgHeight ->
    -- Input: (vector of outputs of buffers, last_i)
    Signal dom (Vec (kSize + 1) (Bool, Unsigned 8), Bool) ->
    -- Output: vector of inputs for Conv1d modules
    Signal dom (Vec kSize (Bool, Unsigned 8, Bool))
switchFromBufs _ inp = mealy switchFromBufsStep initialState $ inp
  where
    initialState :: SwitchFromBufsState kSize imgHeight
    initialState =
        SwitchFromBufsState
            { stage = START_FRAME maxBound
            , startSlicePtr = 0
            }

switchFromBufsStep ::
    forall kSize imgHeight.
    (KnownNat kSize, KnownNat imgHeight, 3 <= kSize, kSize <= imgHeight) =>
    SwitchFromBufsState kSize imgHeight ->
    (Vec (kSize + 1) (Bool, Unsigned 8), Bool) ->
    (SwitchFromBufsState kSize imgHeight, Vec kSize (Bool, Unsigned 8, Bool))
switchFromBufsStep curState (bufsOuts, last_i) =
    (nextState, inputsForConv1ds)
  where
    (dataValid, _) = bufsOuts !! startSlicePtr
    nextPtr =
        if dataValid && last_i
            then satAdd SatWrap startSlicePtr 1
            else startSlicePtr

    -- cyclic slice of length kSize of bufsOuts
    -- starting at index startSlicePtr
    dataFromBufs = init $ rotateLeft bufsOuts startSlicePtr

    kSize = natToNum @kSize :: Index (kSize + 1)
    stageChangeGeneralCondition = dataValid && last_i

    (nextStage, modifiedData) = case stage of
        START_FRAME padRowsCnt -> (nextStage', modifiedData')
          where
            nextStage'
                | stageChangeGeneralCondition =
                    if padRowsCnt == 1
                        then STANDARD 0
                        else START_FRAME (padRowsCnt - 1)
                | otherwise = START_FRAME padRowsCnt
            modifiedData' =
                imap
                    ( \i x ->
                        if i < resize padRowsCnt
                            then dataFromBufs !! padRowsCnt
                            else x
                    )
                    dataFromBufs
        STANDARD rowCnt -> (nextStage', dataFromBufs)
          where
            nextStage'
                | stageChangeGeneralCondition =
                    if rowCnt == maxBound
                        then END_FRAME 1
                        else STANDARD (rowCnt + 1)
                | otherwise = STANDARD rowCnt
        END_FRAME padRowsCnt -> (nextStage', modifiedData')
          where
            nextStage'
                | stageChangeGeneralCondition =
                    if padRowsCnt == maxBound
                        then START_FRAME maxBound
                        else END_FRAME (padRowsCnt + 1)
                | otherwise = END_FRAME padRowsCnt
            modifiedData' =
                imap
                    ( \i x ->
                        if resize i >= (kSize - resize padRowsCnt)
                            then dataFromBufs !! (kSize - 1 - resize padRowsCnt)
                            else x
                    )
                    dataFromBufs

    nextState =
        SwitchFromBufsState
            { stage = nextStage
            , startSlicePtr = nextPtr
            }
    inputsForConv1ds = map (\(validO, dataO) -> (validO, dataO, last_i)) modifiedData

    SwitchFromBufsState stage startSlicePtr = curState
