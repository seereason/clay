{-#LANGUAGE OverloadedStrings#-}

module Clay.FlexboxSpec where

import Clay.Common
import Clay.Flexbox
import Clay.Render
import Clay.Size (px, em, pct)
import Clay.Stylesheet

import Test.Hspec
import Data.Text.Lazy (Text)

compactRender :: Css -> Text
compactRender = renderWith compact []

spec :: Spec
spec = do
  describe "justify-content" $ do
    it "is inherit" $ do
      (compactRender $ justifyContent inherit) `shouldBe` "{justify-content:inherit}"

    it "is center" $ do
      (compactRender $ justifyContent center) `shouldBe` "{justify-content:center}"

    it "is flex-end" $ do
      (compactRender $ justifyContent flexEnd) `shouldBe` "{justify-content:flex-end}"

    it "is flex-start" $ do
      (compactRender $ justifyContent flexStart) `shouldBe` "{justify-content:flex-start}"

    it "is space-around" $ do
      (compactRender $ justifyContent spaceAround) `shouldBe` "{justify-content:space-around}"

    it "is space-between" $ do
      (compactRender $ justifyContent spaceBetween) `shouldBe` "{justify-content:space-between}"

    it "is space-evenly" $ do
      (compactRender $ justifyContent spaceEvenly) `shouldBe` "{justify-content:space-evenly}"

    it "is stretch" $ do
      (compactRender $ justifyContent stretch) `shouldBe` "{justify-content:stretch}"

    it "is other" $ do
      (compactRender $ justifyContent $ other "random") `shouldBe` "{justify-content:random}"

  describe "gap" $ do
    it "sets both gaps" $ do
      (compactRender $ gap (px 4)) `shouldBe` "{gap:4px}"

    it "sets the column gap" $ do
      (compactRender $ columnGap (em 1)) `shouldBe` "{column-gap:1em}"

    it "sets the row gap" $ do
      (compactRender $ rowGap (pct 5)) `shouldBe` "{row-gap:5%}"

  describe "flex factors" $ do
    it "takes a fractional grow factor" $ do
      (compactRender $ flexGrow 0.5) `shouldBe` "{flex-grow:0.5}"

    it "takes a whole shrink factor" $ do
      (compactRender $ flexShrink 1) `shouldBe` "{flex-shrink:1}"

    it "takes fractional factors in the shorthand" $ do
      (compactRender $ flex 1.5 0.25 (px 0)) `shouldBe` "{flex:1.5 0.25 0px}"

  describe "box alignment" $ do
    it "justify-items" $ do
      (compactRender $ justifyItems center) `shouldBe` "{justify-items:center}"

    it "justify-self start" $ do
      (compactRender $ justifySelf start) `shouldBe` "{justify-self:start}"

    it "align-items end" $ do
      (compactRender $ alignItems end) `shouldBe` "{align-items:end}"

    it "place-items" $ do
      (compactRender $ placeItems center stretch) `shouldBe` "{place-items:center stretch}"

    it "place-content" $ do
      (compactRender $ placeContent spaceBetween center) `shouldBe` "{place-content:space-between center}"

    it "place-self" $ do
      (compactRender $ placeSelf auto end) `shouldBe` "{place-self:auto end}"
