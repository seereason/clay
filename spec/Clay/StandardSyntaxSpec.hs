{-# LANGUAGE OverloadedStrings #-}
module Clay.StandardSyntaxSpec where

import Test.Hspec
import Clay
import Clay.Mask (maskComposite, compositeAdd, compositeSubtract, compositeIntersect, compositeExclude)
import Common
import Prelude hiding (span)

spec :: Spec
spec = do
  describe "radial gradients use the standard syntax" $ do
    "{background-image:-webkit-radial-gradient(circle closest-side at center,#ff0000 0%,#0000ff 100%);background-image:-moz-radial-gradient(circle closest-side at center,#ff0000 0%,#0000ff 100%);background-image:-ms-radial-gradient(circle closest-side at center,#ff0000 0%,#0000ff 100%);background-image:-o-radial-gradient(circle closest-side at center,#ff0000 0%,#0000ff 100%);background-image:radial-gradient(circle closest-side at center,#ff0000 0%,#0000ff 100%)}"
      `shouldRenderFrom`
      backgroundImage $ radialGradient sideCenter (circle closestSide) [(red, pct 0), (blue, pct 100)]
    "{background-image:-webkit-repeating-radial-gradient(10px 20px at 30px 40px,#ff0000 0%,#0000ff 100%);background-image:-moz-repeating-radial-gradient(10px 20px at 30px 40px,#ff0000 0%,#0000ff 100%);background-image:-ms-repeating-radial-gradient(10px 20px at 30px 40px,#ff0000 0%,#0000ff 100%);background-image:-o-repeating-radial-gradient(10px 20px at 30px 40px,#ff0000 0%,#0000ff 100%);background-image:repeating-radial-gradient(10px 20px at 30px 40px,#ff0000 0%,#0000ff 100%)}"
      `shouldRenderFrom`
      backgroundImage $ repeatingRadialGradient (px 30, px 40) (elliptical (px 10) (px 20)) [(red, pct 0), (blue, pct 100)]

  describe "mask-composite uses the standard keywords" $ do
    "{-webkit-mask-composite:add;-moz-mask-composite:add;-ms-mask-composite:add;-o-mask-composite:add;mask-composite:add}"
      `shouldRenderFrom` maskComposite compositeAdd
    "{-webkit-mask-composite:subtract;-moz-mask-composite:subtract;-ms-mask-composite:subtract;-o-mask-composite:subtract;mask-composite:subtract}"
      `shouldRenderFrom` maskComposite compositeSubtract
    "{-webkit-mask-composite:intersect;-moz-mask-composite:intersect;-ms-mask-composite:intersect;-o-mask-composite:intersect;mask-composite:intersect}"
      `shouldRenderFrom` maskComposite compositeIntersect
    "{-webkit-mask-composite:exclude;-moz-mask-composite:exclude;-ms-mask-composite:exclude;-o-mask-composite:exclude;mask-composite:exclude}"
      `shouldRenderFrom` maskComposite compositeExclude

  describe "keywords are spelt as in CSS" $ do
    "{display:run-in}" `shouldRenderFrom` display runIn
    "{-webkit-transform-box:content-box;-moz-transform-box:content-box;-ms-transform-box:content-box;-o-transform-box:content-box;transform-box:content-box}"
      `shouldRenderFrom` transformBox transformContentBox
    "{-webkit-transform-box:border-box;-moz-transform-box:border-box;-ms-transform-box:border-box;-o-transform-box:border-box;transform-box:border-box}"
      `shouldRenderFrom` transformBox transformBorderBox
    "{-webkit-transform-box:fill-box;-moz-transform-box:fill-box;-ms-transform-box:fill-box;-o-transform-box:fill-box;transform-box:fill-box}"
      `shouldRenderFrom` transformBox fillBox
    "{-webkit-transform-box:stroke-box;-moz-transform-box:stroke-box;-ms-transform-box:stroke-box;-o-transform-box:stroke-box;transform-box:stroke-box}"
      `shouldRenderFrom` transformBox strokeBox
    "{-webkit-transform-box:view-box;-moz-transform-box:view-box;-ms-transform-box:view-box;-o-transform-box:view-box;transform-box:view-box}"
      `shouldRenderFrom` transformBox viewBox

  describe "perspective() takes a length" $
    "{-webkit-transform:perspective(500px);-moz-transform:perspective(500px);-ms-transform:perspective(500px);-o-transform:perspective(500px);transform:perspective(500px)}"
      `shouldRenderFrom` transform (perspective (px 500))

  describe "outline" $ do
    "{outline:solid 2px #ff0000}" `shouldRenderFrom` outline solid (px 2) red
    "{outline-color:#ff0000}" `shouldRenderFrom` outlineColor red
    "{outline-style:dashed}" `shouldRenderFrom` outlineStyle dashed
    "{outline-width:2px}" `shouldRenderFrom` outlineWidth (px 2)
