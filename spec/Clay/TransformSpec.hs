{-# LANGUAGE OverloadedStrings #-}
module Clay.TransformSpec where

import Test.Hspec
import Clay

spec :: Spec
spec = do
  let renders t txt = plain (unValue (value t)) `shouldBe` txt
  describe "translate" $ do
    it "translateX takes a percentage" $ translateX (pct (-50)) `renders` "translateX(-50%)"
    it "translateY takes a percentage" $ translateY (pct 25) `renders` "translateY(25%)"
    it "translateX takes a length" $ translateX (px 3) `renders` "translateX(3px)"
    it "translateY takes a combined size" $ translateY (pct 50 @+@ px 2) `renders` "translateY(calc(50% + 2px))"
