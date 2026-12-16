{-# LANGUAGE OverloadedStrings, OverloadedLists, TypeApplications #-}
module Clay.PseudoSpec where

import Test.Hspec hiding (focus)
import Clay
import Common
import qualified Clay.Pseudo as Pseudo
import Prelude hiding (not, div, span)

spec :: Spec
spec = do
  describe "not pseudo selector" $ do
    describe "applied to a selector" $ do
      ":not(p){display:none}" `shouldRenderFrom` not p & display none
    describe "applied to a refinement" $ do
      "input:not(:checked){display:none}" `shouldRenderFrom` input # not checked ? display none
    describe "applied to a combined refinement" $ do
      "input:not(:hover:focus){display:none}" `shouldRenderFrom` input # not (hover <> focus) ? display none
    describe "applied to each part of a refinement" $ do
      "input:not(:focus):not(:hover){display:none}" `shouldRenderFrom` input # (not hover <> not focus) ? display none
    describe "applied to both a selector and a refinement" $ do
      ":not(#some-input:not(:checked)){display:none}" `shouldRenderFrom` not ("#some-input" # not checked) & display none
    describe "applied to a overloaded string" $ do
      "#some-input:not(:checked) ~ #some-div > div:not(.test){display:none}" `shouldRenderFrom` "#some-input" # not checked |~ "#some-div" |> div # not @Clay.Selector ".test" ? display none

  describe "newer pseudo-classes" $ do
    describe ":focus-visible" $
      "button:focus-visible{display:none}" `shouldRenderFrom` button # focusVisible ? display none
    describe ":focus-within" $
      "form:focus-within{display:none}" `shouldRenderFrom` form # focusWithin ? display none
    describe ":is" $
      "article:is(h1,h2){display:none}" `shouldRenderFrom` article # is ["h1", "h2"] ? display none
    describe ":where" $
      ":where(.a,.b){display:none}" `shouldRenderFrom` where_ [".a", ".b"] & display none
    describe ":has with a descendant" $
      "a:has(img){display:none}" `shouldRenderFrom` a # has ["img"] ? display none
    describe ":has with a relative selector" $
      "a:has(> img){display:none}" `shouldRenderFrom` a # has ["> img"] ? display none

  describe "newer pseudo-elements" $ do
    describe "::marker" $
      "li::marker{display:none}" `shouldRenderFrom` li # marker ? display none
    describe "::placeholder" $
      "input::placeholder{display:none}" `shouldRenderFrom` input # Pseudo.placeholder ? display none
    describe "::part" $
      "x-tab::part(label tab\\:2){display:none}" `shouldRenderFrom` "x-tab" # part ["label", "tab:2"] ? display none

  describe "attribute case flags" $ do
    describe "case-insensitive" $
      "input[type='text' i]{display:none}" `shouldRenderFrom` input # caseInsensitive ("type" @= "text") ? display none
    describe "case-sensitive" $
      "a[href$='.PDF' s]{display:none}" `shouldRenderFrom` a # caseSensitive ("href" $= ".PDF") ? display none
    describe "leaves presence tests alone" $
      "a[href]{display:none}" `shouldRenderFrom` a # caseInsensitive "@href" ? display none
