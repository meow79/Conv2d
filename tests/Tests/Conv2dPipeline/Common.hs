module Tests.Conv2dPipeline.Common where

import qualified Clash.Prelude as C
import qualified Clash.Sized.Vector as Vec
import Conv2dAutoLastRow (conv2dAutoLastRow)
import Data.Int (Int8)
import Data.Maybe (fromJust)
import Data.Proxy (Proxy (..))
import qualified Graphics.Image as I
import qualified Hedgehog as H
import Prelude

data Kernel = Kernel {weights :: [[Int8]], shift :: Int8}

-- returns pair:
-- (H.PropertyT IO() for passing to H.property, convolved image)
testImage ::
    forall kSize imgWidth cs.
    (C.KnownNat kSize, 3 C.<= kSize, C.KnownNat imgWidth, I.ToY cs Double) =>
    Proxy imgWidth ->
    Proxy kSize ->
    I.Image I.VU cs Double ->
    Kernel ->
    (H.PropertyT IO (), I.Image I.VU I.Y I.Word8)
testImage imgWidthPrx kSizePrx img kernel =
    let
        imgWidth = C.snatToNum (C.snatProxy imgWidthPrx) :: Int
        kSize = C.snatToNum (C.snatProxy kSizePrx) :: Int

        (imgGs, convolvedImg) = convertImgToGrayScaleAndConvolve img kernel
        (imgPxsMat, convolvedImgPxsMat) =
            (toPxsMatrix imgGs, toPxsMatrix convolvedImg)

        expected = getExpectedOut convolvedImgPxsMat kSize

        inpForDut = buildDutInp @kSize kernel imgPxsMat
        dutRes =
            C.simulate
                @C.System
                (conv2dAutoLastRow imgWidthPrx)
                inpForDut

        actualInfty =
            chunksof imgWidth $
                map (\(_, dataO, lastI) -> (C.numConvert dataO :: I.Word8, lastI)) $
                    filter (\(validO, _, _) -> validO) dutRes
        actual = take (length expected) actualInfty
     in
        (expected H.=== actual, convolvedImg)
  where
    toPxsMatrix image =
        map (map (\(I.PixelY e) -> e)) $ I.toLists image

-- returns pair: (grayscale image, convolved grayscale image)
convertImgToGrayScaleAndConvolve ::
    (I.ToY cs Double) =>
    I.Image I.VU cs Double ->
    Kernel ->
    (I.Image I.VU I.Y I.Word8, I.Image I.VU I.Y I.Word8)
convertImgToGrayScaleAndConvolve img kernel =
    let
        -- to grayscale
        imgGs = I.toWord8I $ I.toImageY img

        weightsImgInt =
            I.fromLists $
                (map $ map (\x -> I.PixelX (fromIntegral x :: Int))) $
                    weights kernel
        imgGsInt =
            I.map (\(I.PixelY x) -> I.PixelY (fromIntegral x :: Int)) imgGs

        convolvedImgInt =
            I.map
                (\(I.PixelY x) -> I.PixelY $ x `div` (2 ^ shift kernel))
                $ I.correlate
                    (I.Fill 0)
                    weightsImgInt
                    imgGsInt

        convolvedImgWord8 =
            I.map
                (\(I.PixelY x) -> I.PixelY $ fromIntegral (max 0 $ min x 255))
                convolvedImgInt
     in
        (imgGs, convolvedImgWord8)

getExpectedOut :: [[I.Word8]] -> Int -> [[(I.Word8, Bool)]]
getExpectedOut hipPxsMat kSize = expected
  where
    -- delete floor(kSize / 2) first and last rows,
    -- set values in floor(kSize / 2) left and right columns to zero
    padLen = kSize `div` 2
    padding = replicate padLen 0
    expectedPxsMat =
        map
            ( \row ->
                padding ++ (drop padLen $ take (length row - padLen) row) ++ padding
            )
            $ drop padLen (take (length hipPxsMat - padLen) hipPxsMat)

    -- add flags indicating last pixel in a row
    expected =
        map
            (\row -> map (\px -> (px, False)) (init row) ++ [(last row, True)])
            expectedPxsMat

buildDutInp ::
    (C.KnownNat kSize, 3 C.<= kSize) =>
    Kernel ->
    [[I.Word8]] ->
    [(C.Vec kSize (C.Vec kSize (C.Signed 8)), C.Unsigned 4, Bool, C.Unsigned 8)]
buildDutInp kernel pxsMat = dutInp ++ padding
  where
    weightsSigned8 = map (map C.numConvert) $ weights kernel
    weightsVecs =
        fromJust . Vec.fromList $
            map (fromJust . Vec.fromList) weightsSigned8
    shiftUnsigned4 = fromJust . C.maybeNumConvert $ shift kernel

    dutInp =
        map
            ( \px ->
                ( weightsVecs
                , shiftUnsigned4
                , True
                , C.numConvert px
                )
            )
            $ concat pxsMat

    -- Add padding cycles with valid kernel and valid_i = True:
    -- convolution runs only when valid_i = True, and extra cycles are
    -- needed after the last pixel to output the last row
    padding = repeat (weightsVecs, shiftUnsigned4, True, 0)

chunksof :: Int -> [a] -> [[a]]
chunksof _ [] = []
chunksof n xs = row : chunksof n rest
  where
    (row, rest) = splitAt n xs
