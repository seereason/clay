{-# LANGUAGE OverloadedStrings #-}
module Clay.EmptyListSpec where

import Test.Hspec
import Clay
import qualified Clay.Filter as Filter

-- | A list property given [] renders a valid value: its initial value,
-- never an empty value or a keyword the property does not accept.

spec :: Spec
spec = do
  let renders css txt = renderWith compact [] css `shouldBe` txt
      prefixes k v = "{" <> mconcat [p <> k <> ":" <> v <> ";" | p <- ["-webkit-", "-moz-", "-ms-", "-o-"]] <> k <> ":" <> v <> "}"
  describe "transitions" $ do
    it "transitions" $ transitions [] `renders` "{transition:none}"
    it "properties" $ transitionProperties [] `renders` "{transition-property:none}"
    it "durations" $ transitionDurations [] `renders` "{transition-duration:0s}"
    it "timing functions" $ transitionTimingFunctions [] `renders` "{transition-timing-function:ease}"
    it "delays" $ transitionDelays [] `renders` "{transition-delay:0s}"
  describe "animations" $ do
    it "animations" $ animations [] `renders` prefixes "animation" "none"
    it "delays" $ animationDelays [] `renders` prefixes "animation-delay" "0s"
    it "directions" $ animationDirections [] `renders` prefixes "animation-direction" "normal"
    it "durations" $ animationDurations [] `renders` prefixes "animation-duration" "0s"
    it "iteration counts" $ animationIterationCounts [] `renders` prefixes "animation-iteration-count" "1"
  describe "others" $ do
    it "filters" $ Filter.filters [] `renders` prefixes "filter" "none"
    it "grid-template-columns" $ gridTemplateColumns ([] :: [Size LengthUnit]) `renders` "{grid-template-columns:none}"
    it "grid-template-rows" $ gridTemplateRows ([] :: [Size LengthUnit]) `renders` "{grid-template-rows:none}"
    it "background-image" $ backgroundImages [] `renders` "{background-image:none}"
    it "box-shadow" $ boxShadows ([] :: [(Size LengthUnit, Size LengthUnit, Size LengthUnit, Color)]) `renders` prefixes "box-shadow" "none"
  describe "non-empty lists are unchanged" $ do
    it "transition durations" $ transitionDurations [sec 1, ms 5] `renders` "{transition-duration:1.0s,5.0ms}"
    it "grid-template-columns" $ gridTemplateColumns [px 10, px 20] `renders` "{grid-template-columns:10px 20px}"
