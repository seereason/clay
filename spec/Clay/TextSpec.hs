{-# LANGUAGE OverloadedStrings #-}
module Clay.TextSpec where

import Test.Hspec
import Clay
import Common

spec :: Spec
spec = do
  describe "text-indent (Mozilla examples)" $ do
    describe "<length> values" $ do
      "{text-indent:3mm}" `shouldRenderFrom`
        textIndent . indent $ mm 3
      "{text-indent:40px}" `shouldRenderFrom`
        textIndent . indent $ px 40

    describe "<percentage> value relative to the containing block width" $ do
      "{text-indent:15%}" `shouldRenderFrom`
        textIndent . indent $ pct 15

    describe "Keyword values" $ do
      "{text-indent:5em each-line}" `shouldRenderFrom`
        textIndent . eachLine . indent $ em 5
      "{text-indent:5em hanging}" `shouldRenderFrom`
        textIndent . hanging . indent $ em 5
      "{text-indent:5em hanging each-line}" `shouldRenderFrom`
        textIndent . eachLine . hanging . indent $ em 5

    describe "Global values" $ do
      "{text-indent:inherit}" `shouldRenderFrom`
        textIndent inherit
      "{text-indent:initial}" `shouldRenderFrom`
        textIndent initial
      "{text-indent:unset}" `shouldRenderFrom`
        textIndent unset

  describe "hyphens" $ do
    "{hyphens:none}" `shouldRenderFrom`
      hyphens none
    "{hyphens:manual}" `shouldRenderFrom`
      hyphens manual
    "{hyphens:auto}" `shouldRenderFrom`
      hyphens auto
    "{hyphens:initial}" `shouldRenderFrom`
      hyphens initial
    "{hyphens:inherit}" `shouldRenderFrom`
      hyphens inherit
    "{hyphens:unset}" `shouldRenderFrom`
      hyphens unset
    "{hyphens:nonsense}" `shouldRenderFrom`
      hyphens (other "nonsense")

  describe "hyphenate-character" $ do
    "{hyphenate-character:\"hyphen\"}" `shouldRenderFrom`
      hyphenateCharacter "hyphen"
    "{hyphenate-character:\"\\\"quoted\\\"\"}" `shouldRenderFrom`
      hyphenateCharacter "\"quoted\""
    "{hyphenate-character:auto}" `shouldRenderFrom`
      hyphenateCharacter auto
    "{hyphenate-character:initial}" `shouldRenderFrom`
      hyphenateCharacter initial
    "{hyphenate-character:inherit}" `shouldRenderFrom`
      hyphenateCharacter inherit
    "{hyphenate-character:unset}" `shouldRenderFrom`
      hyphenateCharacter unset
    "{hyphenate-character:nonsense}" `shouldRenderFrom`
      hyphenateCharacter (other "nonsense")

  describe "hyphenate-limit-chars" $ do
    "{hyphenate-limit-chars:10 11 12}" `shouldRenderFrom`
      hyphenateLimitChars 10 11 12
    "{hyphenate-limit-chars:auto 11 unset}" `shouldRenderFrom`
      hyphenateLimitChars auto 11 unset
    "{hyphenate-limit-chars:nonsense initial inherit}" `shouldRenderFrom`
      hyphenateLimitChars (other "nonsense") initial inherit

  describe "newer text properties" $ do
    let renders css txt = renderWith compact [] css `shouldBe` txt
    it "text-decoration-thickness" $ textDecorationThickness (px 2) `renders` "{text-decoration-thickness:2px}"
    it "text-decoration-thickness from-font" $ textDecorationThickness fromFont `renders` "{text-decoration-thickness:from-font}"
    it "text-underline-offset" $ textUnderlineOffset (em 0.2) `renders` "{text-underline-offset:0.2em}"
    it "writing-mode" $ writingMode verticalRl `renders` "{writing-mode:vertical-rl}"
    it "text-orientation" $ textOrientation upright `renders` "{text-orientation:upright}"
  describe "counters" $ do
    let renders css txt = renderWith compact [] css `shouldBe` txt
    it "counter-reset" $ counterReset [("section", 0)] `renders` "{counter-reset:section 0}"
    it "counter-increment two" $ counterIncrement [("a", 1), ("b", -1)] `renders` "{counter-increment:a 1 b -1}"
    it "counter-set none" $ counterSet [] `renders` "{counter-set:none}"
    it "counter()" $ content (counterContent "section") `renders` "{content:counter(section)}"
    it "counter() styled" $ content (counterContentStyled "section" upperRoman) `renders` "{content:counter(section, upper-roman)}"
    it "counters()" $ content (countersContent "item" ".") `renders` "{content:counters(item, \".\")}"
