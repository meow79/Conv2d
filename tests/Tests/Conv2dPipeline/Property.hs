module Tests.Conv2dPipeline.Property where

import qualified Clash.Hedgehog.Promoted.Nat as CH
import qualified Clash.Prelude as C
import Data.Proxy (Proxy (..))
import qualified Graphics.Image as I
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Tasty
import Test.Tasty.Hedgehog
import Test.Tasty.TH
import Tests.Conv2dPipeline.Common
import Prelude

-- Lower bound: the module contract requires kSize >= 3
-- Upper bound is 13, because larger sizes don't add much value for testing.
type KSizeMin = 3
type KSizeMax = 13

-- 64, because larger sizes don't add much value for testing.
type ImageDimMax = 64

prop_testWithRandomImageAndKernel :: H.Property
prop_testWithRandomImageAndKernel =
    H.withTests 300 $
        H.property $
            testWithRndImagesAndSameRndKernel 1

prop_testWithStreamOfRandomFramesAndSameKernel :: H.Property
prop_testWithStreamOfRandomFramesAndSameKernel = H.property $ do
    framesCnt <- H.forAll $ Gen.int $ Range.constant 2 10

    testWithRndImagesAndSameRndKernel framesCnt

testWithRndImagesAndSameRndKernel :: Int -> H.PropertyT IO ()
testWithRndImagesAndSameRndKernel framesCnt = do
    -- generate type-level kSize, imgWidth and imgHeight and add to context
    CH.SomeBoundedSNat (C.SNat :: C.SNat kSize) <-
        H.forAll $
            Gen.filter someBoundedSNatIsOdd $
                CH.genSomeBoundedSNat @KSizeMin @KSizeMax
    -- Lower bound of imageDim must be greater than kSize, so the kernel always fits
    CH.SomeBoundedSNat (C.SNat :: C.SNat imgWidth) <-
        H.forAll $ CH.genSomeBoundedSNat @kSize @ImageDimMax
    CH.SomeBoundedSNat (C.SNat :: C.SNat imgHeight) <-
        H.forAll $ CH.genSomeBoundedSNat @kSize @ImageDimMax

    -- get term-level kSize, imgWidth and imgHeight
    let
        kSize = C.snatToNum $ C.SNat @kSize
        imgWidth = C.snatToNum $ C.SNat @imgWidth
        imgHeight = C.snatToNum $ C.SNat @imgHeight

    images <-
        H.forAll $
            Gen.list (Range.singleton framesCnt) $
                genImage (imgHeight, imgWidth)
    kernel <- H.forAll $ genKernel kSize

    _ <-
        testFramesStream
            (Proxy :: Proxy imgWidth)
            (Proxy :: Proxy imgHeight)
            (Proxy :: Proxy kSize)
            images
            kernel

    return ()
  where
    someBoundedSNatIsOdd :: CH.SomeBoundedSNat lower upperInclusive -> Bool
    someBoundedSNatIsOdd (CH.SomeBoundedSNat sNat) = odd $ C.snatToInteger sNat

genImage :: (Int, Int) -> H.Gen (I.Image I.VU I.RGB Double)
genImage (imgHeight, imgWidth) = do
    pxsMatrix <-
        Gen.list (Range.singleton imgHeight) $
            Gen.list (Range.singleton imgWidth) $
                genPxRGB

    return $ I.fromLists pxsMatrix
  where
    genPxRGB =
        fmap (\(r, g, b) -> I.PixelRGB r g b) $
            C.liftA3
                (,,)
                (Gen.double (Range.constant 0 1))
                (Gen.double (Range.constant 0 1))
                (Gen.double (Range.constant 0 1))

genKernel :: Int -> H.Gen Kernel
genKernel kSize = do
    weights <-
        Gen.list (Range.singleton kSize) $
            Gen.list (Range.singleton kSize) $
                Gen.int8 (Range.constantBounded)
    let
        sumOfPosWeights =
            sum $
                map (\w -> toInteger $ max 0 w) $
                    concat weights
        -- max pixel value in Conv2d result is (sumOfPosWeights * 255)
        -- if we shift it right by safeShift bits, it will be <= 255,
        -- so there will not be saturation
        safeShift = ceiling $ (logBase 2 $ fromIntegral (max 1 sumOfPosWeights) :: Double)

    -- How many bits below safeShift shift may go
    let pixelsSpreadMax = 3

    k <- Gen.int $ Range.constant 0 pixelsSpreadMax
    -- shift must be <= 15: it has type Unsigned 4 in the DUT
    -- shift = min(15, max(0, safeShift - k)):
    -- k = 0 -> result pixel <= 255 (no saturation if safeShift <= 15)
    -- k > 0 -> result pixel scales by 2^k vs k=0; saturates if > 255
    let shift = min 15 $ max 0 (safeShift - k)

    return Kernel{weights = weights, shift = fromIntegral shift}

accumTests :: TestTree
accumTests = $(testGroupGenerator)
