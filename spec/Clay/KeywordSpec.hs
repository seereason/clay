{-# LANGUAGE OverloadedStrings #-}
module Clay.KeywordSpec where

import Test.Hspec
import Clay

-- Each property accepts only its own keywords.  The rejected cases
-- (borderStyle wavy, textDecorationStyle groove, boxSizing paddingBox,
-- borderCollapse hidden, fontSize auto) are type errors, so they can't be
-- written here; these tests check that the shared keywords still work
-- for every property that takes them.

spec :: Spec
spec = do
  let renders css txt = renderWith compact [] css `shouldBe` txt
  describe "line styles" $ do
    it "solid border" $ borderStyle solid `renders` "{border-style:solid}"
    it "groove border" $ borderStyle groove `renders` "{border-style:groove}"
    it "hidden border" $ borderStyle hidden `renders` "{border-style:hidden}"
    it "auto outline" $ outlineStyle auto `renders` "{outline-style:auto}"
    it "dashed text decoration" $ textDecorationStyle dashed `renders` "{text-decoration-style:dashed}"
    it "wavy text decoration" $ textDecorationStyle wavy `renders` "{text-decoration-style:wavy}"
    it "border shorthand" $ border (px 1) dotted red `renders` "{border:1px dotted #ff0000}"
  describe "box edges" $ do
    it "box-sizing border-box" $ boxSizing borderBox `renders` "{-webkit-box-sizing:border-box;-moz-box-sizing:border-box;-ms-box-sizing:border-box;-o-box-sizing:border-box;box-sizing:border-box}"
    it "background-origin padding-box" $ backgroundOrigin (origin paddingBox) `renders` "{background-origin:padding-box}"
    it "background-clip content-box" $ backgroundClip (boxClip contentBox) `renders` "{background-clip:content-box}"
  describe "collapse" $ do
    it "border-collapse collapse" $ borderCollapse collapse `renders` "{border-collapse:collapse}"
    it "border-collapse separate" $ borderCollapse separate `renders` "{border-collapse:separate}"
    it "visibility collapse" $ visibility collapse `renders` "{visibility:collapse}"
  describe "colors" $ do
    -- color none and backgroundColor auto are type errors.
    it "inherit is still a color" $ color inherit `renders` "{color:inherit}"
    it "transparent is a color" $ backgroundColor transparent `renders` "{background-color:rgba(0,0,0,0)}"
