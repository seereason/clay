{-# LANGUAGE OverloadedStrings #-}
module Clay.EffectSpec where

import Test.Hspec
import Clay
import qualified Clay.Filter as Filter

spec :: Spec
spec = do
  let renders css txt = renderWith compact [] css `shouldBe` txt
  describe "gradients" $ do
    it "runs toward a corner" $
      backgroundImage (linearGradient (corner sideTop sideRight) [(red, pct 0), (blue, pct 100)])
        `renders` "{background-image:linear-gradient(to top right,#ff0000 0%,#0000ff 100%)}"
    it "takes stops without positions" $
      backgroundImage (linearGradient (straight sideBottom) [stop red, stop blue])
        `renders` "{background-image:linear-gradient(to bottom,#ff0000,#0000ff)}"
    it "takes lengths, double positions and hints" $
      backgroundImage (linearGradient (angular (deg 90)) [stopAt red (px 10), hint (pct 30), stopBetween blue (pct 50) (pct 70)])
        `renders` "{background-image:linear-gradient(90deg,#ff0000 10px,30%,#0000ff 50% 70%)}"
    it "draws a conic gradient" $
      backgroundImage (conicGradient (Just (deg 45)) sideCenter [stopAt red (deg 0), stopAt blue (deg 90)])
        `renders` "{background-image:conic-gradient(from 45deg at center,#ff0000 0deg,#0000ff 90deg)}"
    it "draws a repeating conic gradient from straight up" $
      backgroundImage (repeatingConicGradient (Nothing :: Maybe (Angle Deg)) (pct 25, pct 75) [stop red, stopAt blue (deg 30)])
        `renders` "{background-image:repeating-conic-gradient(at 25% 75%,#ff0000,#0000ff 30deg)}"
  describe "backdrop-filter" $ do
    it "is prefixed for Safari" $
      backdropFilter (Filter.blur (px 4)) `renders` "{-webkit-backdrop-filter:blur(4px);backdrop-filter:blur(4px)}"
    it "renders none for an empty list" $
      backdropFilters [] `renders` "{-webkit-backdrop-filter:none;backdrop-filter:none}"
  describe "blend modes" $ do
    it "mix-blend-mode" $ mixBlendMode blendMultiply `renders` "{mix-blend-mode:multiply}"
    it "background-blend-mode" $ backgroundBlendModes [blendScreen, blendColorDodge] `renders` "{background-blend-mode:screen,color-dodge}"
  describe "isolation" $ do
    it "isolate" $ isolation isolate `renders` "{isolation:isolate}"
  describe "clip-path" $ do
    it "inset" $ clipPath (clipInset (px 1) (px 2) (px 3) (px 4)) `renders` "{clip-path:inset(1px 2px 3px 4px)}"
    it "circle" $ clipPath (clipCircle (pct 50) sideCenter) `renders` "{clip-path:circle(50% at center)}"
    it "polygon" $ clipPath (clipPolygon [(pct 0, pct 0), (pct 100, pct 0), (pct 50, pct 100)])
      `renders` "{clip-path:polygon(0% 0%,100% 0%,50% 100%)}"
    it "path" $ clipPath (clipPathData "M0 0L10 10") `renders` "{clip-path:path(\"M0 0L10 10\")}"
    it "url" $ clipPath (clipUrl "#c") `renders` "{clip-path:url(\"#c\")}"
    it "shape in a box" $ clipPath (clipShapeIn (clipCircle (pct 50) sideCenter) paddingBoxEdge)
      `renders` "{clip-path:circle(50% at center) padding-box}"
    it "none" $ clipPath none `renders` "{clip-path:none}"
