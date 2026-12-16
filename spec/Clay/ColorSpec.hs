{-# LANGUAGE OverloadedStrings #-}
module Clay.ColorSpec where

import           Clay.Color
import           Clay.Property                     (plain, unValue, value)
import           Control.Exception                 (evaluate)
import           Control.Exception.Base            (SomeException)
import           Test.Hspec

someException :: Selector SomeException
someException = const True

spec :: Spec
spec = do
    describe "toRgba" $ do
        it "gives back the same Rgba" $
            toRgba (Rgba 255 255 255 1) `shouldBe` Rgba 255 255 255 1
        it "will not accept an Other" $
            evaluate (toRgba (Other "auto")) `shouldThrow` someException
        it "translates a whiteRgba Hsla" $
            toRgba (Hsla 360 100 100 1) `shouldBe` Rgba 255 255 255 1
        it "translates a blackRgba Hsla" $
            toRgba (Hsla 0 0 0 1) `shouldBe` Rgba 0 0 0 1
        it "translates a red Hsla" $
            toRgba (Hsla 0 100 50 1) `shouldBe` Rgba 255 0 0 1
        it "translates a green Hsla" $
            toRgba (Hsla 120 100 50 1) `shouldBe` Rgba 0 255 0 1
        it "translates a blue Hsla" $
            toRgba (Hsla 240 100 50 1) `shouldBe` Rgba 0 0 255 1
        it "translates a random Hsla color" $ do
            toRgba (Hsla 99 61 82 0.5) `shouldBe` Rgba 201 237 181 0.5
            toRgba (Hsla 154 79 46 1) `shouldBe` Rgba 25 210 130 1

        it "rounds channels to the nearest value" $
            toRgba (Hsla 99 61 82 1) `shouldBe` Rgba 201 237 181 1
    describe "toHsla" $ do
        it "gives back the same Hsla" $
            toHsla (Hsla 0 0 0 0) `shouldBe` Hsla 0 0 0 0
        it "will not accept an Other" $
            evaluate (toHsla (Other "auto")) `shouldThrow` someException
        it "translates a whiteRgba Rgba" $
            toHsla (Rgba 255 255 255 1) `shouldBe` Hsla 0 0 100 1
        it "translates a blackRgba Rgba" $
            toHsla (Rgba 0 0 0 1) `shouldBe` Hsla 0 0 0 1
        it "translates a red Rgba" $
            toHsla (Rgba 255 0 0 1) `shouldBe` Hsla 0 100 50 1
        it "translates a green Rgba" $
            toHsla (Rgba 0 255 0 1) `shouldBe` Hsla 120 100 50 1
        it "translates a blue Rgba" $
            toHsla (Rgba 0 0 255 1) `shouldBe` Hsla 240 100 50 1
        it "translates a random Rgba color" $ do
            toHsla (Rgba 201 237 181 0.5) `shouldBe` Hsla 99 60.9 82 0.5
            toHsla (Rgba 20 168 104 1) `shouldBe` Hsla 154 78.7 36.9 1

    describe "lerp" $ do
        let whiteRgba = Rgba 255 255 255 1
        let blackRgba = Rgba 0 0 0 1
        let halfRgba =  Rgba 127 127 127 1
        let transparentRgba = Rgba 255 255 255 0
        let transparentBlack = Rgba 0 0 0 0
        let halfTransparent = Rgba 127 127 127 0.5

        let whiteHsla = Hsla 0 0 100 1
        let blackHsla = Hsla 0 0 0 1
        let transparentHsla = Hsla 0 0 100 0
        let transparentBlackHsla = Hsla 0 0 0 0

        it "gives roughly the same HSL color back" $
            lerp 0.5 (Hsla 100 50 50 1) (Hsla 100 50 50 1)
                `shouldBe` Hsla 100 49.8 50 1
        it "gives the same RGB color back" $
            lerp 0.2 (Rgba 201 237 181 0.5) (Rgba 201 237 181 0.5)
                `shouldBe` Rgba 201 237 181 0.5
        it "gives the same color back at zero, and moves alpha smoothly" $ do
            lerp 0 transparentRgba whiteRgba `shouldBe` transparentRgba
            lerp 0.001 transparentRgba whiteRgba `shouldBe` Rgba 255 255 255 0.001
            lerp (-0.001) transparentRgba whiteRgba `shouldBe` transparentRgba
            lerp 0 transparentHsla whiteHsla `shouldBe` transparentHsla
            lerp 0.001 transparentHsla whiteHsla `shouldBe` Hsla 0 0 100 0.001
            lerp (-0.001) transparentHsla whiteHsla `shouldBe` transparentHsla
        it "gives the same color back at negative 1 if the color is lower than the bound" $ do
            lerp (-1.0) transparentRgba whiteRgba `shouldBe` transparentRgba
            lerp (-1.0) transparentHsla whiteHsla `shouldBe` transparentHsla
        it "gives the bound color at 100%" $ do
            lerp 1.0 transparentRgba whiteRgba `shouldBe` whiteRgba
            lerp 1.001 transparentRgba whiteRgba `shouldBe` whiteRgba
            lerp 2.0 transparentRgba whiteRgba `shouldBe` whiteRgba
            lerp 0.999 transparentRgba whiteRgba `shouldBe` Rgba 255 255 255 0.999
            lerp 1.0 transparentHsla whiteHsla `shouldBe` whiteHsla
            lerp 1.001 transparentHsla whiteHsla `shouldBe` whiteHsla
            lerp 2.0 transparentHsla whiteHsla `shouldBe` whiteHsla
            lerp 0.999 transparentHsla whiteHsla `shouldBe` Hsla 0 0 100 0.999
        it "gives the right halfway color" $ do
            lerp 0.5 blackRgba whiteRgba `shouldBe` halfRgba
            lerp 0.5 transparentBlack whiteRgba `shouldBe` halfTransparent
            lerp 0.501 blackRgba whiteRgba `shouldBe` halfRgba
            lerp 0.499 blackRgba whiteRgba `shouldBe` halfRgba
            lerp 0.5 blackHsla whiteHsla `shouldBe` Hsla 0 0 49.8 1
            lerp 0.5 transparentBlackHsla whiteHsla `shouldBe` Hsla 0 0 49.8 0.5
            lerp 0.501 blackHsla whiteHsla `shouldBe` Hsla 0 0 49.8 1
            lerp 0.499 blackHsla whiteHsla `shouldBe` Hsla 0 0 49.8 1
        it "should lerp backwards" $ do
            lerp 0 whiteRgba blackRgba `shouldBe` whiteRgba
            lerp 1.0 whiteRgba blackRgba `shouldBe` blackRgba
            lerp 0.5 whiteRgba blackRgba `shouldBe` Rgba 128 128 128 1
            lerp 0 whiteHsla blackHsla `shouldBe` whiteHsla
            lerp 1.0 whiteHsla blackHsla `shouldBe` blackHsla
            lerp 0.5 whiteHsla blackHsla`shouldBe` Hsla 0 0 50.2 1
        it "should lerp down" $ do
            lerp (-1.0) blackRgba whiteRgba `shouldBe` blackRgba
            lerp (-0.5) blackRgba whiteRgba `shouldBe` blackRgba
            lerp (-0.5) halfRgba whiteRgba `shouldBe` Rgba 63 63 63 1
            lerp (-1.0) blackHsla whiteHsla  `shouldBe` blackHsla
            lerp (-0.5) blackHsla whiteHsla `shouldBe` blackHsla
            lerp (-0.5) (Hsla 0 0 50 0.5) whiteHsla `shouldBe` Hsla 0 0 25.5 0.25
        it "should lerp a red color" $ do
            lerp 0.5 (Rgba 255 0 0 1) whiteRgba `shouldBe` Rgba 255 127 127 1
            lerp (-0.5) (Rgba 255 0 0 1) whiteRgba `shouldBe` Rgba 255 0 0 1
            lerp 0.5 (Rgba 255 0 0 1) blackRgba `shouldBe` Rgba 128 0 0 1
            lerp (-0.5) (Rgba 255 0 0 1) blackRgba `shouldBe` Rgba 255 0 0 1

            lerp 0.5 (Hsla 0 100 50 1) whiteRgba `shouldBe` Hsla 0 100 74.9 1
            lerp 0.5 (Hsla 0 100 50 1) blackRgba `shouldBe` Hsla 0 100 25.1 1
        it "should lerp a green color" $ do
            lerp 0.5 (Rgba 0 255 0 1) whiteRgba `shouldBe` Rgba 127 255 127 1
            lerp (-0.5) (Rgba 0 255 0 1) whiteRgba `shouldBe` Rgba 0 255 0 1
            lerp 0.5 (Rgba 0 255 0 1) blackRgba `shouldBe` Rgba 0 128 0 1

            lerp 0.5 (Hsla 120 100 50 1) whiteRgba `shouldBe` Hsla 120 100 74.9 1
            lerp 0.5 (Hsla 120 100 50 1) blackRgba `shouldBe` Hsla 120 100 25.1 1
        it "should lerp a blue color" $ do
            lerp 0.5 (Rgba 0 0 255 1) whiteRgba `shouldBe` Rgba 127 127 255 1
            lerp (-0.5) (Rgba 0 0 255 1) whiteRgba `shouldBe` Rgba 0 0 255 1
            lerp 0.5 (Rgba 0 0 255 1) blackRgba `shouldBe` Rgba 0 0 128 1

            lerp 0.5 (Hsla 240 100 50 1) whiteRgba `shouldBe` Hsla 240 100 74.9 1
            lerp 0.5 (Hsla 240 100 50 1) blackRgba `shouldBe` Hsla 240 100 25.1 1
        it "should lerp a random color" $ do
            lerp 0.5 (Rgba 201 237 181 0.5) whiteRgba `shouldBe` Rgba 228 246 218 0.75
            lerp 0.5 (Rgba 201 237 181 0.5) blackRgba `shouldBe` Rgba 101 119 91 0.75

            lerp 0.5 (Hsla 99 61 82 0.5) whiteRgba `shouldBe` Hsla 99 60.9 91 0.75
            lerp 0.5 (Hsla 99 61 82 0.5) blackRgba `shouldBe` Hsla 99 13.3 41.2 0.75

    describe "lighten" $ do
        it "lightens an HSL color by a factor" $
            lighten 0.2 (Hsla 154 79 46 1) `shouldBe` Hsla 154 67.3 56.9 1
        it "lightens an RGB color by a factor" $
            lighten 0.2 (Rgba 25 210 130 1) `shouldBe` Rgba 71 219 155 1
        it "does not lighten an HSL color past white" $
            lighten 0.8 (Hsla 154 79 46 1) `shouldBe` Hsla 154 67.3 89.2 1
        it "does not lighten an RGB color past white" $
            lighten 0.8 (Rgba 25 210 130 1) `shouldBe` Rgba 209 246 230 1

    describe "alpha" $ do
        it "lighten and darken keep a translucent color's alpha" $ do
            lighten 0.5 (Rgba 100 100 100 0.5) `shouldBe` Rgba 177 177 177 0.5
            darken 0.5 (Rgba 100 100 100 0.5) `shouldBe` Rgba 50 50 50 0.5
            darken 0.5 (Hsla 0 0 50 0.25) `shouldBe` Hsla 0 0 25.1 0.25
        it "lerp moves alpha by the exact fraction" $ do
            lerp 0.25 (Rgba 0 0 0 0) (Rgba 0 0 0 1) `shouldBe` Rgba 0 0 0 0.25
            lerp 0.5 (Rgba 0 0 0 0.25) (Rgba 0 0 0 0.75) `shouldBe` Rgba 0 0 0 0.5
            lerp 2 (Rgba 0 0 0 0.5) (Rgba 0 0 0 1) `shouldBe` Rgba 0 0 0 1

    describe "darken" $ do
        it "darken an HSL color by a factor" $
            darken 0.2 (Hsla 154 79 46 1) `shouldBe` Hsla 154 78.7 36.9 1
        it "darken an RGB color by a factor" $
            darken 0.2 (Rgba 25 210 130 1) `shouldBe` Rgba 20 168 104 1
        it "does not darken an HSL color past black" $
            darken 0.8 (Hsla 154 79 46 1) `shouldBe` Hsla 154 78.7 9.2 1
        it "does not darken an RGB color past black" $
            darken 0.8 (Rgba 25 210 130 1) `shouldBe` Rgba 5 42 26 1

    describe "rendering" $ do
        let rendered = plain . unValue . value
        it "renders saturation and lightness as the percentages given" $ do
            rendered (hsl 120 50 50) `shouldBe` "hsl(120,50%,50%)"
            rendered (hsla 120 12.5 75 0.5) `shouldBe` "hsla(120,12.5%,75%,0.5)"
        it "agrees with the conversion to RGB" $ do
            rendered (toRgba (hsl 120 100 50)) `shouldBe` "#00ff00"
            rendered (toHsla (rgb 0 255 0)) `shouldBe` "hsl(120,100%,50%)"
        it "renders lightened and darkened HSL colors as percentages" $
            rendered (darken 0.2 (hsl 154 79 46)) `shouldBe` "hsl(154,78.7%,36.9%)"
        it "renders small alpha values without an exponent" $ do
            rendered (rgba 0 0 0 0.0125) `shouldBe` "rgba(0,0,0,0.0125)"
            rendered (rgba 0 0 0 0.00001) `shouldBe` "rgba(0,0,0,0.00001)"
            rendered (hsla 0 0 0 0.05) `shouldBe` "hsla(0,0%,0%,0.05)"
            rendered (rgba 0 0 0 0.2) `shouldBe` "rgba(0,0,0,0.2)"
        it "clamps channels and alpha into range" $ do
            rendered (rgb 300 0 0) `shouldBe` "#ff0000"
            rendered (rgb (-5) 16 255) `shouldBe` "#0010ff"
            rendered (rgba 300 (-1) 0 0.5) `shouldBe` "rgba(255,0,0,0.5)"
            rendered (rgba 0 0 0 2) `shouldBe` "#000000"
            rendered (rgba 0 0 0 (-1)) `shouldBe` "rgba(0,0,0,0)"
            rendered (hsla 0 150 (-10) 1.5) `shouldBe` "hsl(0,100%,0%)"
        it "wraps the hue round the colour wheel" $ do
            rendered (hsl 480 100 50) `shouldBe` "hsl(120,100%,50%)"
            rendered (hsl (-120) 100 50) `shouldBe` "hsl(240,100%,50%)"
            toRgba (hsl (-120) 100 50) `shouldBe` Rgba 0 0 255 1
