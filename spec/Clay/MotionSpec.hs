{-# LANGUAGE OverloadedStrings #-}
module Clay.MotionSpec where

import Test.Hspec
import Clay

spec :: Spec
spec = do
  let renders css txt = renderWith compact [] css `shouldBe` txt
  describe "timing functions" $ do
    it "steps with jump-none" $ transitionTimingFunction (steps 4 jumpNone) `renders` "{transition-timing-function:steps(4, jump-none)}"
    it "steps with jump-both" $ animationTimingFunction (steps 2 jumpBoth) `renders` "{animation-timing-function:steps(2, jump-both)}"
    it "linear()" $ transitionTimingFunction (linearPoints [(0, Nothing), (0.25, Just 75), (1, Nothing)])
      `renders` "{transition-timing-function:linear(0, 0.25 75%, 1)}"
  describe "transition-behavior" $ do
    it "allow-discrete" $ transitionBehavior allowDiscrete `renders` "{transition-behavior:allow-discrete}"
  describe "animation-fill-mode" $ do
    it "both" $ animationFillMode fillBoth `renders` "{animation-fill-mode:both}"
  describe "individual transforms" $ do
    it "translate" $ translateProperty (px 10) (pct 50) `renders` "{translate:10px 50%}"
    it "rotate" $ rotateProperty (deg 45) `renders` "{rotate:45deg}"
    it "rotate about an axis" $ rotateAxisProperty 0 1 0 (deg 90) `renders` "{rotate:0 1 0 90deg}"
    it "scale" $ scaleProperty 1.5 1 `renders` "{scale:1.5 1}"
  describe "perspective" $ do
    it "property" $ perspectiveProperty (px 800) `renders` "{perspective:800px}"
    it "none" $ perspectiveProperty none `renders` "{perspective:none}"
    it "origin" $ perspectiveOrigin (pct 50) (pct 0) `renders` "{perspective-origin:50% 0%}"
