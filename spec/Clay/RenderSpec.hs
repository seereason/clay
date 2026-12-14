{-# LANGUAGE OverloadedStrings #-}
module Clay.RenderSpec where

import Clay.Render (htmlInline, withBanner)
import Test.Hspec
import Clay
import qualified Clay.Media

spec :: Spec
spec = do
    describe "compact" $ do
        it "with mempty produces empty compact CSS" $
            renderWith compact [] mempty `shouldBe` ""
    describe "htmlInline" $ do
        it "with rules produces compact inline css" $ do
            let css = do background red
                         color white
            renderWith htmlInline [] css `shouldBe` "background:#ff0000;color:#ffffff"
        it "with discarded selectors" $ do
            let css = body ? do background red
                                color white
            renderWith htmlInline [] css `shouldBe` "background:#ff0000;color:#ffffff"
    describe "compact commenting" $ do
        it "with mempty produces no annotation" $ do
            renderWith compact [] (mempty `commenting` display displayNone) `shouldBe` "{display:none}"
        it "with commenting produces no comment" $ do
            renderWith compact [] ("test" `commenting` display displayNone) `shouldBe` "{display:none}"
    describe "pretty commenting" $ do
        it "with no commenting produces no annotation" $ do
            renderWith pretty [] (display displayNone) `shouldBe`
                withBanner "\n{\n  display : none;\n}\n\n"
        it "with mempty produces empty annotation" $ do
            renderWith pretty [] (mempty `commenting` display displayNone) `shouldBe`
                withBanner "\n{\n  display : none /*  */;\n}\n\n"
        it "with commenting produces no comment" $ do
            renderWith pretty [] ("test" `commenting` display displayNone) `shouldBe`
                withBanner "\n{\n  display : none /* test */;\n}\n\n"
    describe "!important" $ do
        it "renders !important" $ do
            renderWith compact [] (important $ background red) `shouldBe` "{background:#ff0000 !important}"

    describe "rule order" $ do
        it "keeps a media query before a later plain rule" $ do
            let css = do query Clay.Media.screen [] (p ? color red)
                         p ? color blue
            renderWith compact [] css `shouldBe`
                "@media screen{p{color:#ff0000}}p{color:#0000ff}"
        it "keeps a plain rule before a later media query" $ do
            let css = do p ? color blue
                         query Clay.Media.screen [] (p ? color red)
            renderWith compact [] css `shouldBe`
                "p{color:#0000ff}@media screen{p{color:#ff0000}}"
        it "keeps nested rules and queries in source order within a scope" $ do
            let css = Clay.div ? do
                        color white
                        query Clay.Media.print [] (color black)
                        p ? color blue
            renderWith compact [] css `shouldBe`
                "div{color:#ffffff}@media print{div{color:#000000}}div p{color:#0000ff}"
        it "still puts @import before other rules" $ do
            let css = do p ? color blue
                         importUrl "a.css"
            renderWith compact [] css `shouldBe`
                "@import url(a.css);p{color:#0000ff}"
