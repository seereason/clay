{-# LANGUAGE OverloadedStrings #-}
module Clay.LogicalSpec where

import Test.Hspec
import Clay

spec :: Spec
spec = do
  let renders css txt = renderWith compact [] css `shouldBe` txt
  describe "inset" $ do
    it "one value" $ insetAll nil `renders` "{inset:0}"
    it "four values" $ inset4 (px 1) (px 2) (px 3) (px 4) `renders` "{inset:1px 2px 3px 4px}"
    it "logical" $ (insetInlineStart (px 1) >> insetBlock (pct 5)) `renders` "{inset-inline-start:1px;inset-block:5%}"
  describe "logical sizes" $ do
    it "inline and block" $ (inlineSize (px 10) >> maxBlockSize (em 2)) `renders` "{inline-size:10px;max-block-size:2em}"
  describe "logical margins and padding" $ do
    it "margins" $ (marginInline auto >> marginBlockEnd (px 4)) `renders` "{margin-inline:auto;margin-block-end:4px}"
    it "padding" $ (paddingInlineStart (em 1) >> paddingBlock nil) `renders` "{padding-inline-start:1em;padding-block:0}"
  describe "logical borders" $ do
    it "border-inline-start" $ borderInlineStart (px 1) solid red `renders` "{border-inline-start:1px solid #ff0000}"
    it "border-block" $ borderBlock (px 2) dashed blue `renders` "{border-block:2px dashed #0000ff}"
  describe "display" $ do
    it "contents" $ display displayContents `renders` "{display:contents}"
    it "flow-root" $ display flowRoot `renders` "{display:flow-root}"
    it "table-row-group is lower case" $ display tableRowGroup `renders` "{display:table-row-group}"
  describe "text-align start still works" $ do
    it "start" $ textAlign start `renders` "{text-align:start}"
