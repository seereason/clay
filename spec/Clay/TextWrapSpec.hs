{-# LANGUAGE OverloadedStrings #-}
module Clay.TextWrapSpec where

import Test.Hspec
import Clay (inherit, auto, normal)
import Clay.TextWrap
import Common
import Prelude hiding (span)

spec :: Spec
spec = do
  describe "text-wrap" $ do
    "{text-wrap:nowrap}" `shouldRenderFrom` textWrap nowrap
    "{text-wrap:balance}" `shouldRenderFrom` textWrap balance

  describe "text-wrap-mode" $ do
    "{text-wrap-mode:wrap}" `shouldRenderFrom` textWrapMode wrap
    "{text-wrap-mode:nowrap}" `shouldRenderFrom` textWrapMode nowrap
    "{text-wrap-mode:inherit}" `shouldRenderFrom` textWrapMode inherit

  describe "text-wrap-style" $ do
    "{text-wrap-style:auto}" `shouldRenderFrom` textWrapStyle auto
    "{text-wrap-style:balance}" `shouldRenderFrom` textWrapStyle balance
    "{text-wrap-style:pretty}" `shouldRenderFrom` textWrapStyle pretty
    "{text-wrap-style:stable}" `shouldRenderFrom` textWrapStyle stable

  describe "white-space-collapse" $ do
    "{white-space-collapse:collapse}" `shouldRenderFrom` whiteSpaceCollapse collapse
    "{white-space-collapse:preserve}" `shouldRenderFrom` whiteSpaceCollapse preserve
    "{white-space-collapse:preserve-breaks}" `shouldRenderFrom` whiteSpaceCollapse preserveBreaks
    "{white-space-collapse:preserve-spaces}" `shouldRenderFrom` whiteSpaceCollapse preserveSpaces
    "{white-space-collapse:normal}" `shouldRenderFrom` whiteSpaceCollapse normal
