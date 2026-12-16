{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-deprecations #-}
module Clay.StandardSyntaxSpec where

import Test.Hspec
import Clay
import Clay.Mask (maskComposite, compositeAdd, compositeSubtract, compositeIntersect, compositeExclude)
import Common
import Prelude hiding (span)

spec :: Spec
spec = do
  describe "radial gradients use the standard syntax" $ do
    "{background-image:radial-gradient(circle closest-side at center,#ff0000 0%,#0000ff 100%)}"
      `shouldRenderFrom`
      backgroundImage $ radialGradient sideCenter (circle closestSide) [(red, pct 0), (blue, pct 100)]
    "{background-image:repeating-radial-gradient(10px 20px at 30px 40px,#ff0000 0%,#0000ff 100%)}"
      `shouldRenderFrom`
      backgroundImage $ repeatingRadialGradient (px 30, px 40) (elliptical (px 10) (px 20)) [(red, pct 0), (blue, pct 100)]

  describe "linear gradients name the side they run toward" $ do
    "{background-image:linear-gradient(to right,#ff0000 0%,#0000ff 100%)}"
      `shouldRenderFrom` backgroundImage $ hGradient red blue
    "{background-image:linear-gradient(to bottom,#ff0000 0%,#0000ff 100%)}"
      `shouldRenderFrom` backgroundImage $ vGradient red blue
    "{background-image:repeating-linear-gradient(to right,#ff0000 0%,#0000ff 100%)}"
      `shouldRenderFrom` backgroundImage $ hRepeatingGradient red blue
    "{background-image:repeating-linear-gradient(to bottom,#ff0000 0%,#0000ff 100%)}"
      `shouldRenderFrom` backgroundImage $ vRepeatingGradient red blue
    "{background-image:linear-gradient(to left,#ff0000 0%,#0000ff 100%)}"
      `shouldRenderFrom` backgroundImage $ linearGradient (straight sideLeft) [(red, pct 0), (blue, pct 100)]
    "{background-image:linear-gradient(to top,#ff0000 0%,#0000ff 100%)}"
      `shouldRenderFrom` backgroundImage $ linearGradient (straight sideTop) [(red, pct 0), (blue, pct 100)]
    "{background-image:linear-gradient(45deg,#ff0000 0%,#0000ff 100%)}"
      `shouldRenderFrom` backgroundImage $ linearGradient (angular (deg 45)) [(red, pct 0), (blue, pct 100)]

  describe "mask-composite uses the standard keywords" $ do
    "{mask-composite:add}"
      `shouldRenderFrom` maskComposite compositeAdd
    "{mask-composite:subtract}"
      `shouldRenderFrom` maskComposite compositeSubtract
    "{mask-composite:intersect}"
      `shouldRenderFrom` maskComposite compositeIntersect
    "{mask-composite:exclude}"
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

  describe "prefixes" $ do
    "{background-image:linear-gradient(to right,#ff0000 0%,#0000ff 100%)}"
      `shouldRenderFrom` backgroundImage $ hGradient red blue
    "{-webkit-mask-image:none;mask-image:none}"
      `shouldRenderFrom` maskImage none

  describe "the background shorthand puts a slash between position and size" $ do
    "{background:center top / cover}"
      `shouldRenderFrom` background (placed sideCenter sideTop, cover)
    "{background:#ff0000 0px 0px / 10px 20px}"
      `shouldRenderFrom` background (red, (positioned (px 0) (px 0), px 10 `by` px 20))

  describe "positions use the standard keywords" $ do
    "{background-position:center center}"
      `shouldRenderFrom` backgroundPosition (placed sideCenter sideCenter)
    "{background-position:center top}"
      `shouldRenderFrom` backgroundPosition (placed sideMiddle sideTop)

  describe "available renders the standard stretch keyword" $ do
    "{width:stretch}"
      `shouldRenderFrom` width available
