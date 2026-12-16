{-# LANGUAGE OverloadedStrings #-}
module Clay.ColorFunctionSpec where

import Test.Hspec
import Clay

spec :: Spec
spec = do
  let renders c txt = renderWith compact [] (color c) `shouldBe` ("{color:" <> txt <> "}")
  describe "CSS Color 4 and 5" $ do
    it "currentcolor" $ currentColor `renders` "currentcolor"
    it "hwb" $ hwb 120 30 40 `renders` "hwb(120 30% 40%)"
    it "hwb with alpha" $ hwba 120 30 40 0.5 `renders` "hwb(120 30% 40% / 0.5)"
    it "lab" $ lab 50 40 59.5 `renders` "lab(50 40 59.5)"
    it "lch with alpha" $ lcha 52.2 72.2 50 0.5 `renders` "lch(52.2 72.2 50 / 0.5)"
    it "oklab" $ oklab 0.6 0.1 (-0.1) `renders` "oklab(0.6 0.1 -0.1)"
    it "oklch" $ oklch 0.7 0.15 180 `renders` "oklch(0.7 0.15 180)"
    it "color()" $ colorIn displayP3 1 0.5 0 `renders` "color(display-p3 1 0.5 0)"
    it "color() with alpha" $ colorInA srgbLinear 1 0 0 0.25 `renders` "color(srgb-linear 1 0 0 / 0.25)"
    it "color-mix" $
      colorMix oklchSpace (red, Just 40) (blue, Nothing) `renders` "color-mix(in oklch, #ff0000 40%, #0000ff)"
    it "relative colour" $
      relativeColor "oklch" red ["calc(l + 0.1)", "c", "h"] `renders` "oklch(from #ff0000 calc(l + 0.1) c h)"
    it "light-dark" $ lightDark white black `renders` "light-dark(#ffffff, #000000)"
    it "nests" $
      lightDark (colorMix srgb (currentColor, Nothing) (white, Just 10)) black
        `renders` "light-dark(color-mix(in srgb, currentcolor, #ffffff 10%), #000000)"
