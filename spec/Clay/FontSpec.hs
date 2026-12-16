{-# LANGUAGE OverloadedStrings #-}
module Clay.FontSpec where

import Test.Hspec
import Clay
import Common
import qualified Clay.Font as Font

spec :: Spec
spec = do
  describe "font" $ do
    describe "generates proper code" $ do
      "{font:14px \"Helvetica\",sans-serif,serif}"
      `shouldRenderFrom`
      font $ Required (px 14) Nothing ["Helvetica"] [sansSerif, serif]
    describe "with a line height" $ do
      "{font:14px/1.5 \"Helvetica\",sans-serif,serif}"
        `shouldRenderFrom` font $ Required (px 14) (Just (unitless 1.5)) ["Helvetica"] [sansSerif, serif]
      "{font:14px/20px \"Helvetica\",\"Arial\"}"
        `shouldRenderFrom` font $ Required (px 14) (Just (px 20)) ["Helvetica", "Arial"] []
      "{font:14px/20px serif}"
        `shouldRenderFrom` font $ Required (px 14) (Just (px 20)) [] [serif]

  describe "system font keywords" $ do
    it "font caption" $
      renderWith compact [] (font Font.caption) `shouldBe` "{font:caption}"
    it "font smallCaption" $
      renderWith compact [] (font smallCaption) `shouldBe` "{font:small-caption}"
    it "font statusBar" $
      renderWith compact [] (font statusBar) `shouldBe` "{font:status-bar}"

  describe "newer font properties" $ do
    let renders css txt = renderWith compact [] css `shouldBe` txt
    it "font-display" $ fontDisplay fontDisplaySwap `renders` "{font-display:swap}"
    it "unicode-range" $ unicodeRange [codePoint 0x41, codeRange 0 0xFF] `renders` "{unicode-range:U+41,U+0-FF}"
    it "font-feature-settings" $ fontFeatureSettings [("liga", 0), ("tnum", 1)] `renders` "{font-feature-settings:\"liga\" 0, \"tnum\" 1}"
    it "font-feature-settings empty" $ fontFeatureSettings [] `renders` "{font-feature-settings:normal}"
    it "font-variation-settings" $ fontVariationSettings [("wght", 450.5)] `renders` "{font-variation-settings:\"wght\" 450.5}"
    it "font-variant-caps" $ fontVariantCaps allSmallCaps `renders` "{font-variant-caps:all-small-caps}"
    it "font-variant-numeric" $ fontVariantNumeric [tabularNums, slashedZero] `renders` "{font-variant-numeric:tabular-nums slashed-zero}"
    it "font-variant-ligatures none" $ fontVariantLigatures [none] `renders` "{font-variant-ligatures:none}"
    it "font-variant-position" $ fontVariantPosition positionSuper `renders` "{font-variant-position:super}"
    it "font-variant-east-asian" $ fontVariantEastAsian [jis04, eastAsianFullWidth] `renders` "{font-variant-east-asian:jis04 full-width}"
    it "system-ui" $ fontFamily ["Inter"] [systemUi, uiSansSerif] `renders` "{font-family:\"Inter\", system-ui,ui-sans-serif}"
