{-# LANGUAGE OverloadedStrings #-}
module Clay.CustomPropertySpec where

import Test.Hspec
import Clay

spec :: Spec
spec = do
  let renders css txt = renderWith compact [] css `shouldBe` txt
  describe "custom properties" $ do
    it "sets one" $ customProperty "gap" (px 4) `renders` "{--gap:4px}"
    it "takes any value" $ customProperty "brand" red `renders` "{--brand:#ff0000}"
    it "escapes the name" $ customProperty "a:b" (px 1) `renders` "{--a\\:b:1px}"
  describe "var()" $ do
    it "is a size" $ width (var_ "gap") `renders` "{width:var(--gap)}"
    it "is a color" $ color (var_ "brand") `renders` "{color:var(--brand)}"
    it "takes a fallback" $ marginTop (varOr "gap" (px 4)) `renders` "{margin-top:var(--gap, 4px)}"
    it "fallback may itself be a var" $
      color (varOr "a" (varOr "b" red :: Color)) `renders` "{color:var(--a, var(--b, #ff0000))}"
