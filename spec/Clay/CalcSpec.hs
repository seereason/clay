{-# LANGUAGE OverloadedStrings #-}
module Clay.CalcSpec where

import Test.Hspec
import Clay

-- Whether fr and max-content are kept out of calc() is a compile-time
-- property: (@+@) (fr 1) (px 1) and (@+@) maxContent (px 1) don't
-- type-check, because FlexUnit and Intrinsic have no Calc instance.
-- These tests check that the sizes that are allowed still work.

spec :: Spec
spec = do
  let renders css txt = renderWith compact [] css `shouldBe` txt
  describe "calc operands" $ do
    it "adds a percentage and a length" $
      plain (unValue (value (pct 50 @+@ px 2))) `shouldBe` "calc(50% + 2px)"
    it "scales a length" $
      plain (unValue (value (px 10 @* 2))) `shouldBe` "calc(2 * 10px)"
  describe "sizes outside calc" $ do
    it "fr is a grid trackSize size" $
      gridTemplateColumns [fr 1, fr 2] `renders` "{grid-template-columns:1fr 2fr}"
    it "trackSize mixes kinds of size in one list" $
      gridTemplateColumns [fr 1, trackSize (em 10), trackSize maxContent] `renders` "{grid-template-columns:1fr 10em max-content}"
    it "intrinsic sizes are widths" $
      width fitContent `renders` "{width:fit-content}"
    it "stretch is a size" $
      width stretch `renders` "{width:stretch}"
  describe "newer units" $ do
    it "small viewport inline" $ width (svi 50) `renders` "{width:50svi}"
    it "dynamic viewport min" $ height (dvmin 10) `renders` "{height:10dvmin}"
    it "container inline" $ fontSize (cqi 5) `renders` "{font-size:5cqi}"
    it "container max" $ width (cqmax 20) `renders` "{width:20cqmax}"
  describe "stepped value functions" $ do
    it "round" $ width (roundSize roundDown (vw 33) (px 10)) `renders` "{width:round(down, 33vw, 10px)}"
    it "mod" $ width (modSize (pct 100) (px 7)) `renders` "{width:mod(100%, 7px)}"
    it "rem" $ width (remSize (px 18) (px 5)) `renders` "{width:rem(18px, 5px)}"
    it "abs of a sum" $ width (absSize (px 10 @-@ vw 5)) `renders` "{width:abs((10px - 5vw))}"
    it "inside calc" $ width (roundSize roundNearest (pct 50) (px 1) @+@ px 2) `renders` "{width:calc(round(nearest, 50%, 1px) + 2px)}"
