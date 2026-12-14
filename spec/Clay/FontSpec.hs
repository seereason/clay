{-# LANGUAGE OverloadedStrings #-}
module Clay.FontSpec where

import Test.Hspec
import Clay
import Common

spec :: Spec
spec = do
  describe "font" $ do
    describe "generates proper code" $ do
      "{font:14px \"Helvetica\",sans-serif,serif}"
      `shouldRenderFrom`
      font $ Required (px 14) Nothing ["Helvetica"] [sansSerif, serif]
    describe "with a line height" $ do
      "{font:14px/1.5 \"Helvetica\",sans-serif,serif}"
        `shouldRenderFrom` font $ Required (px 14) (Just (unitless 1.5)) ["Helvetica"] [sansSerif, serif]
      "{font:14px/20px \"Helvetica\",\"Arial\"}"
        `shouldRenderFrom` font $ Required (px 14) (Just (px 20)) ["Helvetica", "Arial"] []
      "{font:14px/20px serif}"
        `shouldRenderFrom` font $ Required (px 14) (Just (px 20)) [] [serif]
