module Conv2dPipeline where

import Clash.Prelude
import ComputeRow (computeRow)
import Conv1d (mealyConv1d)
import Data.Proxy (Proxy (..))
import LineBuffer (lineBuffer)
import SwitchFromBufs (switchFromBufs)
import SwitchToBufs (switchToBufs)

conv2dPipeline ::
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
    -- Input: (weights, shift_i, valid_i, data_i, last_row_i)
    Signal
        dom
        (Vec kSize (Vec kSize (Signed 8)), Unsigned 4, Bool, Unsigned 8, Bool) ->
    -- Output: (valid_o, data_o, last_row_o)
    Signal dom (Bool, Unsigned 8, Bool)
conv2dPipeline proxyIW proxyIH input = output
  where
    (weights, shift_i, valid_i, data_i, last_row_i) = unbundle input

    -- input -> switch 1-to-(kSize+1)
    switchToBufsOut =
        register def
            $ switchToBufs @kSize
            $ bundle (valid_i, data_i, last_row_i)

    -- switch 1-to-(kSize+1) -> line buffers
    -- Registers after line buffers aren't needed,
    -- because lineBuffer's internal RAM already introduces a one-cycle delay
    lineBufsOuts =
        map (lineBuffer proxyIW)
            $ unbundle switchToBufsOut

    -- line buffers -> switch (kSize+1)-to-kSize
    switchFromBufsOut =
        (switchFromBufs @kSize) proxyIH
            $ bundle
                ( bundle lineBufsOuts
                , -- delay by 2 cycles, because before switchFromBufs data
                  -- passes through 2 modules: switchToBufs and lineBuffer
                  delayForNCycles (Proxy :: Proxy 2) last_row_i
                )

    -- switch (kSize+1)-to-kSize -> conv1d modules
    conv1dsOuts =
        let
            addWeights = liftA2
                $ \(validI, dataI, lastI) ws -> (validI, dataI, lastI, ws)
            weightsUnbundled = unbundle weights

            inpsForConv1ds =
                imap (\i x -> addWeights x (weightsUnbundled !! i))
                    $ unbundle switchFromBufsOut
         in
            map (register def . mealyConv1d @kSize) inpsForConv1ds

    -- conv1d modules -> ComputeRow module
    output =
        let
            (validI, _, lastI) = unbundle $ head' conv1dsOuts
            conv1dDataOuts = map (fmap (\(_, dataO, _) -> dataO)) conv1dsOuts
            inpForComputeRow = bundle (validI, bundle conv1dDataOuts, lastI, shift_i)
         in
            register def $ fmap (computeRow @kSize) inpForComputeRow

delayForNCycles ::
    forall a n dom.
    ( KnownNat n
    , 1 <= n
    , NFDataX a
    , HiddenClockResetEnable dom
    ) =>
    Proxy n ->
    (Signal dom a) ->
    (Signal dom a)
delayForNCycles _ inp = mealy helper (repeat undefined) $ inp
  where
    helper ::
        Vec n a ->
        a ->
        (Vec n a, a)
    helper s x = (s <<+ x, head' s)

-- allow the use of 'head' on 'Vec n a' if 1 <= n
head' ::
    forall a n.
    (KnownNat n, 1 <= n) =>
    Vec n a -> a
head' = leToPlus @1 @n head
