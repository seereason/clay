{-# LANGUAGE OverloadedStrings #-}
module Clay.DynamicSpec where

import Test.Hspec
import Clay
import Prelude hiding (all)

spec :: Spec
spec = do
  let renders css txt = renderWith compact [] css `shouldBe` txt
      prefixes k v = "{" <> mconcat [p <> k <> ":" <> v <> ";" | p <- ["-webkit-", "-moz-", "-ms-", "-o-"]] <> k <> ":" <> v <> "}"
  describe "user-select takes the standard values" $ do
    it "auto" $ userSelect auto `renders` prefixes "user-select" "auto"
    it "text" $ userSelect selectText `renders` prefixes "user-select" "text"
    it "none" $ userSelect none `renders` prefixes "user-select" "none"
    it "contain" $ userSelect contain `renders` prefixes "user-select" "contain"
    it "all" $ userSelect all `renders` prefixes "user-select" "all"
