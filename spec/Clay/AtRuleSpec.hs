{-# LANGUAGE OverloadedStrings #-}
module Clay.AtRuleSpec where

import Test.Hspec
import Clay
import qualified Clay.Media as Media
import Prelude hiding (div)

spec :: Spec
spec = do
  let renders css txt = renderWith compact [] css `shouldBe` txt
  describe "@layer" $ do
    it "puts rules in a named layer" $
      layer "base" (p ? color red) `renders` "@layer base{p{color:#ff0000}}"
    it "puts rules in an anonymous layer" $
      anonymousLayer (p ? color red) `renders` "@layer{p{color:#ff0000}}"
    it "declares layer order" $
      layers ["reset", "base"] `renders` "@layer reset, base;"
    it "keeps a layer in source order" $
      (layers ["a"] >> p ? color red) `renders` "@layer a;p{color:#ff0000}"
  describe "@supports" $ do
    it "tests a declaration" $
      supports (supportsDeclaration (display grid)) (div ? display grid)
        `renders` "@supports (display: grid){div{display:grid}}"
    it "tests several declarations together" $
      supports (supportsDeclaration (display grid >> gap (px 1))) (div ? display grid)
        `renders` "@supports (display: grid) and (gap: 1px){div{display:grid}}"
    it "combines conditions" $
      supports (supportsOr [supportsDeclaration (display grid), supportsNot (supportsSelector (a # has ["img"]))]) (div ? display grid)
        `renders` "@supports (display: grid) or (not selector(a:has(img))){div{display:grid}}"
    it "nests inside a selector like a media query" $
      (div ? supports (supportsDeclaration (display grid)) (display grid))
        `renders` "@supports (display: grid){div{display:grid}}"
  describe "@container" $ do
    it "queries the nearest container" $
      container Nothing [Media.atLeast "width" (px 400)] (p ? color red)
        `renders` "@container (width >= 400px){p{color:#ff0000}}"
    it "queries a named container" $
      container (Just "sidebar") [Media.atLeast "width" (px 400), Media.below "height" (px 900)] (p ? color red)
        `renders` "@container sidebar (width >= 400px) and (height < 900px){p{color:#ff0000}}"
    it "declares a container" $
      (containerType inlineSizeContainer >> containerName ["sidebar"])
        `renders` "{container-type:inline-size;container-name:sidebar}"
  describe "@scope" $ do
    it "with a root and a limit" $
      atScope (Just ".card") (Just ".content") (img ? width (pct 100))
        `renders` "@scope (.card) to (.content){img{width:100%}}"
    it "with no prelude" $
      atScope Nothing Nothing (img ? width (pct 100))
        `renders` "@scope{img{width:100%}}"
  describe "@starting-style" $ do
    it "nests inside a selector" $
      (div ? startingStyle (opacity 0))
        `renders` "@starting-style{div{opacity:0}}"
  describe "@property" $ do
    it "registers a custom property" $
      registerProperty "gap" "<length>" False (Just (px 0))
        `renders` "@property --gap{syntax:\"<length>\";inherits:false;initial-value:0px}"
    it "with no initial value" $
      registerProperty "any" "*" True (Nothing :: Maybe Value)
        `renders` "@property --any{syntax:\"*\";inherits:true}"
  describe "@import inside a group" $ do
    it "is still hoisted" $
      layer "x" (importUrl "a.css") `renders` "@import url(\"a.css\");@layer x{}"
