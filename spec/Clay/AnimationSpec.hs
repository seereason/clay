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
        "@-webkit-keyframes fade{0% {opacity:0}}@-moz-keyframes fade{0% {opacity:0}}@-ms-keyframes fade{0% {opacity:0}}@-o-keyframes fade{0% {opacity:0}}@keyframes fade{0% {opacity:0}}"
    it "escapes a name that would break out of the rule" $
      keyframes "a}b" [] `renders`
        "@-webkit-keyframes a\\}b{}@-moz-keyframes a\\}b{}@-ms-keyframes a\\}b{}@-o-keyframes a\\}b{}@keyframes a\\}b{}"
  describe "animation-name" $ do
    it "escapes a string literal as an identifier" $
      animationName "x;y" `renders`
        "{-webkit-animation-name:x\\;y;-moz-animation-name:x\\;y;-ms-animation-name:x\\;y;-o-animation-name:x\\;y;animation-name:x\\;y}"
    it "escapes a name that starts with a digit" $
      animationName (animationNamed "2s") `renders`
        "{-webkit-animation-name:\\32 s;-moz-animation-name:\\32 s;-ms-animation-name:\\32 s;-o-animation-name:\\32 s;animation-name:\\32 s}"
    it "accepts none" $
      animationName none `renders`
        "{-webkit-animation-name:none;-moz-animation-name:none;-ms-animation-name:none;-o-animation-name:none;animation-name:none}"
