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
