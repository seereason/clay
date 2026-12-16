{-# LANGUAGE OverloadedStrings #-}
module Clay.AnimationSpec where

import Test.Hspec
import Clay

spec :: Spec
spec = do
  let renders css txt = renderWith compact [] css `shouldBe` txt
  describe "keyframes" $ do
    it "uses a plain name as written" $
      keyframes "fade" [(0, opacity 0)] `renders`
        "@keyframes fade{0% {opacity:0}}"
    it "escapes a name that would break out of the rule" $
      keyframes "a}b" [] `renders`
        "@keyframes a\\}b{}"
  describe "animation-name" $ do
    it "escapes a string literal as an identifier" $
      animationName "x;y" `renders`
        "{animation-name:x\\;y}"
    it "escapes a name that starts with a digit" $
      animationName (animationNamed "2s") `renders`
        "{animation-name:\\32 s}"
    it "accepts none" $
      animationName none `renders`
        "{animation-name:none}"
