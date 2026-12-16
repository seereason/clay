{-# LANGUAGE OverloadedStrings, OverloadedLists #-}
module Clay.BoxSpec where

import Test.Hspec
import Clay
import Common

spec :: Spec
spec = do
  describe "box-shadow (Mozilla examples)" $ do
    describe "none" $ do
      "{box-shadow:none}" `shouldRenderAsFrom`
        "{box-shadow:none}" $
          boxShadow [none]

    describe "offset-x | offset-y | color" $ do
      "{box-shadow:60px -16px teal}" `shouldRenderAsFrom`
        "{box-shadow:60px -16px #008080}" $
          boxShadow . pure . bsColor teal $ shadow (px 60) (px (-16))

    describe "offset-x | offset-y | blur-radius | color" $ do
      "{box-shadow:10px 5px 5px black}" `shouldRenderAsFrom`
        "{box-shadow:10px 5px 5px #000000}" $
          boxShadow [bsColor black $ shadowWithBlur (px 10) (px 5) (px 5)]

    describe "offset-x | offset-y | blur-radius | spread-radius | color" $ do
      "{box-shadow:2px 2px 2px 1px rgba(0, 0, 0, 0.2)}" `shouldRenderAsFrom`
        "{box-shadow:2px 2px 2px 1px rgba(0,0,0,0.2)}" $
          boxShadow [rgba 0 0 0 0.2 `bsColor` shadowWithSpread (px 2) (px 2) (px 2) (px 1)]

    describe "inset | offset-x | offset-y | color" $ do
      "{box-shadow:inset 5em 1em gold}" `shouldRenderAsFrom`
        "{box-shadow:inset 5em 1em #ffd700}" $
          boxShadow [bsInset $ gold `bsColor` shadow (em 5) (em 1)]

    describe "Any number of shadows, separated by commas" $ do
      "{box-shadow:3px 3px red, -1em 0 0.4em olive}" `shouldRenderAsFrom`
        "{box-shadow:3px 3px #ff0000,-1em 0 0.4em #808000}" $
          boxShadow
          [ red `bsColor` shadow (px 3) (px 3)
          , olive `bsColor` shadowWithBlur (em (-1)) nil (em 0.4)
          ]

    describe "Global keywords" $ do
      "{box-shadow:inherit}" `shouldRenderAsFrom`
        "{box-shadow:inherit}" $
          boxShadow [inherit]
      "{box-shadow:initial}" `shouldRenderAsFrom`
        "{box-shadow:initial}" $
          boxShadow [initial]
      "{box-shadow:unset}" `shouldRenderAsFrom`
        "{box-shadow:unset}" $
          boxShadow [unset]
