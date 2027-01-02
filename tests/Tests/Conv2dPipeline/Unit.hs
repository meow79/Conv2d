module Tests.Conv2dPipeline.Unit where

import qualified Clash.Prelude as C
import Data.Proxy (Proxy (..))
import qualified Graphics.Image as I
import qualified Hedgehog as H
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import Test.Tasty
import Test.Tasty.Hedgehog
import Test.Tasty.TH
import Tests.Conv2dPipeline.Common
import Prelude

buildResPath :: [Char] -> [Char]
buildResPath filename = "tests/images/results/" ++ filename

readImgAndTestAndWriteConvolved ::
    forall kSize imgWidth imgHeight.
    ( C.KnownNat kSize
    , 3 C.<= kSize
    , C.KnownNat imgWidth
    , C.KnownNat imgHeight
    , kSize C.<= imgHeight
    ) =>
    Proxy imgWidth ->
    Proxy imgHeight ->
    Proxy kSize ->
    FilePath ->
    FilePath ->
    Kernel ->
    H.Property
readImgAndTestAndWriteConvolved imgWidthPrx imgHeightPrx kSizePrx imgPath resPath kernel =
    H.withTests 1 $ H.property $ do
        img <- H.evalIO $ I.readImageRGB I.VU imgPath

        [convolvedImg] <-
            testFramesStream imgWidthPrx imgHeightPrx kSizePrx [img] kernel

        H.evalIO $ do
            createDirectoryIfMissing True $ takeDirectory resPath
            I.writeImage resPath (I.toDoubleI convolvedImg)

{- Some simple tests -}
prop_testIdentityWhite_6x6 :: H.Property
prop_testIdentityWhite_6x6 =
    readImgAndTestAndWriteConvolved
        (Proxy :: Proxy 6)
        (Proxy :: Proxy 6)
        (Proxy :: Proxy 3)
        "tests/images/white_6x6.jpg"
        (buildResPath "white_6x6.jpg")
        (Kernel{weights = [[0, 0, 0], [0, 1, 0], [0, 0, 0]], shift = 0})

prop_testIdentityGradGray_6x6 :: H.Property
prop_testIdentityGradGray_6x6 =
    readImgAndTestAndWriteConvolved
        (Proxy :: Proxy 6)
        (Proxy :: Proxy 6)
        (Proxy :: Proxy 3)
        "tests/images/grad_gray_6x6.jpg"
        (buildResPath "grad_gray_6x6.jpg")
        (Kernel{weights = [[0, 0, 0], [0, 1, 0], [0, 0, 0]], shift = 0})

prop_testIdentityGradColor_12x12 :: H.Property
prop_testIdentityGradColor_12x12 =
    readImgAndTestAndWriteConvolved
        (Proxy :: Proxy 12)
        (Proxy :: Proxy 12)
        (Proxy :: Proxy 3)
        "tests/images/grad_color_12x12.jpg"
        (buildResPath "grad_color_12x12.jpg")
        (Kernel{weights = [[0, 0, 0], [0, 1, 0], [0, 0, 0]], shift = 0})

{- Various kernels on real image 640x480 -}
-- Kernels 3x3
testDinoK3 :: FilePath -> Kernel -> H.Property
testDinoK3 =
    readImgAndTestAndWriteConvolved
        (Proxy :: Proxy 640)
        (Proxy :: Proxy 480)
        (Proxy :: Proxy 3)
        "tests/images/dino_640x480.jpg"

prop_testEmbossDino_640x480_KSize3 :: H.Property
prop_testEmbossDino_640x480_KSize3 =
    testDinoK3
        (buildResPath "dino_emboss_k3.jpg")
        (Kernel{weights = [[-2, -1, 0], [-1, 1, 1], [0, 1, 2]], shift = 0})

prop_testSharpenDino_640x480_KSize3 :: H.Property
prop_testSharpenDino_640x480_KSize3 =
    testDinoK3
        (buildResPath "dino_sharpen_k3.jpg")
        (Kernel{weights = [[0, -1, 0], [-1, 5, -1], [0, -1, 0]], shift = 0})

prop_testLaplacianDino_640x480_KSize3 :: H.Property
prop_testLaplacianDino_640x480_KSize3 =
    testDinoK3
        (buildResPath "dino_laplacian_k3.jpg")
        (Kernel{weights = [[0, -1, 0], [-1, 4, -1], [0, -1, 0]], shift = 0})

prop_testSobelVerticalDino_640x480_KSize3 :: H.Property
prop_testSobelVerticalDino_640x480_KSize3 =
    testDinoK3
        (buildResPath "dino_sobel_vertical_k3.jpg")
        (Kernel{weights = [[-1, 0, 1], [-2, 0, 2], [-1, 0, 1]], shift = 0})

prop_testSobelHorizontalDino_640x480_KSize3 :: H.Property
prop_testSobelHorizontalDino_640x480_KSize3 =
    testDinoK3
        (buildResPath "dino_sobel_horizontal_k3.jpg")
        (Kernel{weights = [[-1, -2, -1], [0, 0, 0], [1, 2, 1]], shift = 0})

prop_testGaussianBlurDino_640x480_KSize3 :: H.Property
prop_testGaussianBlurDino_640x480_KSize3 =
    testDinoK3
        (buildResPath "dino_gaussian_blur_k3.jpg")
        (Kernel{weights = [[1, 2, 1], [2, 4, 2], [1, 2, 1]], shift = 4})

-- Kernels 5x5
testDinoK5 :: FilePath -> Kernel -> H.Property
testDinoK5 =
    readImgAndTestAndWriteConvolved
        (Proxy :: Proxy 640)
        (Proxy :: Proxy 480)
        (Proxy :: Proxy 5)
        "tests/images/dino_640x480.jpg"

prop_testSobelVerticalDino_640x480_KSize5 :: H.Property
prop_testSobelVerticalDino_640x480_KSize5 =
    testDinoK5
        (buildResPath "dino_sobel_vertical_k5.jpg")
        ( Kernel
            { weights =
                [ [-1, -2, 0, 2, 1]
                , [-4, -8, 0, 8, 4]
                , [-6, -12, 0, 12, 6]
                , [-4, -8, 0, 8, 4]
                , [-1, -2, 0, 2, 1]
                ]
            , shift = 0
            }
        )

prop_testLaplacianDino_640x480_KSize5 :: H.Property
prop_testLaplacianDino_640x480_KSize5 =
    testDinoK5
        (buildResPath "dino_laplacian_k5.jpg")
        ( Kernel
            { weights =
                [ [0, 0, -1, 0, 0]
                , [0, -1, 2, -1, 0]
                , [-1, -2, 16, -2, -1]
                , [0, -1, -2, -1, 0]
                , [0, 0, -1, 0, 0]
                ]
            , shift = 0
            }
        )

prop_testGaussianBlurDino_640x480_KSize5 :: H.Property
prop_testGaussianBlurDino_640x480_KSize5 =
    testDinoK5
        (buildResPath "dino_gaussian_blur_k5.jpg")
        ( Kernel
            { weights =
                [ [1, 4, 6, 4, 1]
                , [4, 16, 24, 16, 4]
                , [6, 24, 36, 24, 6]
                , [4, 16, 24, 16, 4]
                , [1, 4, 6, 4, 1]
                ]
            , shift = 8
            }
        )

accumTests :: TestTree
accumTests = $(testGroupGenerator)
