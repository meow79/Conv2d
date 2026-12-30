module Tests.Conv2dPipeline.Common where

import qualified Clash.Prelude as C
import qualified Clash.Sized.Vector as Vec
import Conv2dAutoLastRow (conv2dAutoLastRow)
import Data.Int (Int8)
import Data.Maybe (fromJust)
import Data.Proxy (Proxy (..))
import qualified Graphics.Image as I
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Prelude

data Kernel = Kernel {weights :: [[Int8]], shift :: Int8} deriving (Show)

-- Tests conv2dAutoLastRow on given kernel and stream of given images
-- with random input valid flags.
-- Returns list of convolved images, which can then be written on disk.
testFramesStream ::
    forall kSize imgWidth imgHeight cs.
    ( C.KnownNat kSize
    , 3 C.<= kSize
    , C.KnownNat imgWidth
    , C.KnownNat imgHeight
    , kSize C.<= imgHeight
    , I.ToY cs Double
    ) =>
    Proxy imgWidth ->
    Proxy imgHeight ->
    Proxy kSize ->
    [I.Image I.VU cs Double] ->
    Kernel ->
    H.PropertyT IO ([I.Image I.VU I.Y I.Word8])
testFramesStream imgWidthPrx imgHeightPrx kSizePrx imgs kernel = do
    let
        imgWidth = C.snatToNum (C.snatProxy imgWidthPrx) :: Int
        kSize = C.snatToNum (C.snatProxy kSizePrx) :: Int

        (imgsGs, convolvedImgs) =
            unzip $
                map (\img -> convertImgToGrayScaleAndConvolve img kernel) imgs
        (imgsPxsMats, convolvedImgsPxsMats) =
            (map toPxsMatrix imgsGs, map toPxsMatrix convolvedImgs)

        expectedResults =
            map (\img -> getExpectedOutForOneImg img kSize) $
                convolvedImgsPxsMats
        expected = concat expectedResults

    let pxsCnt = sum $ map (\img -> let (rows, cols) = I.dims img in rows * cols) imgsGs
    falseValidCnt <- H.forAll $ Gen.int $ Range.constant 0 pxsCnt
    randomValids <-
        H.forAll $
            Gen.shuffle $
                replicate pxsCnt True ++ replicate falseValidCnt False

    let
        rowsStream = concat imgsPxsMats
        inpForDut = buildDutInp @kSize kernel rowsStream randomValids
        dutRes =
            C.simulate
                @C.System
                (conv2dAutoLastRow imgWidthPrx imgHeightPrx)
                inpForDut

        actualInfty =
            chunksof imgWidth $
                map (\(_, dataO, lastI) -> (C.numConvert dataO :: I.Word8, lastI)) $
                    filter (\(validO, _, _) -> validO) dutRes
        actual = take (length expected) actualInfty

    -- print input images in readable way if test fails
    H.annotateShow $ imgsPxsMats

    expected H.=== actual
    pure convolvedImgs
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
                    I.Edge
                    weightsImgInt
                    imgGsInt

        convolvedImgWord8 =
            I.map
                (\(I.PixelY x) -> I.PixelY $ fromIntegral (max 0 $ min x 255))
                convolvedImgInt
     in
        (imgGs, convolvedImgWord8)

getExpectedOutForOneImg :: [[I.Word8]] -> Int -> [[(I.Word8, Bool)]]
getExpectedOutForOneImg hipPxsMat kSize = expected
  where
    -- set values in floor(kSize / 2) left and right columns to zero
    padLen = kSize `div` 2
    padding = replicate padLen 0
    expectedPxsMat =
        map
            ( \row ->
                padding ++ (drop padLen $ take (length row - padLen) row) ++ padding
            )
            hipPxsMat

    -- add flags indicating last pixel in a row
    expected =
        map
            (\row -> map (\px -> (px, False)) (init row) ++ [(last row, True)])
            expectedPxsMat

buildDutInp ::
    (C.KnownNat kSize, 3 C.<= kSize) =>
    Kernel ->
    [[I.Word8]] ->
    [Bool] ->
    [(C.Vec kSize (C.Vec kSize (C.Signed 8)), C.Unsigned 4, Bool, C.Unsigned 8)]
buildDutInp kernel pxsMat valids = build (concat pxsMat) valids ++ padding
  where
    weightsSigned8 = map (map C.numConvert) $ weights kernel
    weightsVecs =
        fromJust . Vec.fromList $
            map (fromJust . Vec.fromList) weightsSigned8
    shiftUnsigned4 = fromJust . C.maybeNumConvert $ shift kernel

    build [] _ = []
    build pxs@(curPx : restPxs) (curValid : restValids)
        | curValid =
            (weightsVecs, shiftUnsigned4, True, C.numConvert curPx)
                : build restPxs restValids
        | otherwise =
            (weightsVecs, shiftUnsigned4, False, 0)
                : build pxs restValids
    build _ [] = error "number of pixels is greater than number of true valid flags"

    -- Add padding cycles with valid kernel and valid_i = True:
    -- convolution runs only when valid_i = True, and extra cycles are
    -- needed after the last pixel to output the last row
    padding = repeat (weightsVecs, shiftUnsigned4, True, 0)

chunksof :: Int -> [a] -> [[a]]
chunksof _ [] = []
chunksof n xs = row : chunksof n rest
  where
    (row, rest) = splitAt n xs
