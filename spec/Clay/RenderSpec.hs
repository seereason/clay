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
    describe "escaping" $ do
        it "escapes byClass names" $ do
            renderWith compact [] (star # byClass "md:flex" ? color red) `shouldBe`
                ".md\\:flex{color:#ff0000}"
        it "escapes a leading digit in byId names" $ do
            renderWith compact [] (star # byId "2col" ? color red) `shouldBe`
                "#\\32 col{color:#ff0000}"
        it "leaves selector string literals as written" $ do
            renderWith compact [] (".foo.bar" ? color red) `shouldBe`
                ".foo.bar{color:#ff0000}"
        it "renders plain attribute values unchanged" $ do
            renderWith compact [] (input # ("type" @= "text") ? color red) `shouldBe`
                "input[type='text']{color:#ff0000}"
        it "escapes quotes in attribute values" $ do
            renderWith compact [] (a # ("href" @= "x'] , body { color: red } a[x='") ? color red) `shouldBe`
                "a[href='x\\'] , body { color: red } a[x=\\'']{color:#ff0000}"
        it "escapes backslashes and newlines in attribute values" $ do
            renderWith compact [] (a # ("title" ^= "a\\b\nc") ? color red) `shouldBe`
                "a[title^='a\\\\b\\a c']{color:#ff0000}"
        it "passes CSS escapes in strings through" $ do
            renderWith compact [] (content (stringContent "\\f101")) `shouldBe`
                "{content:\"\\f101\"}"
        it "escapes a trailing backslash in strings" $ do
            renderWith compact [] (content (stringContent "My \"F\\")) `shouldBe`
                "{content:\"My \\\"F\\\\\"}"
        it "escapes newlines in strings" $ do
            renderWith compact [] (content (stringContent "a\nb")) `shouldBe`
                "{content:\"a\\a b\"}"
        it "stops a comment from closing early" $ do
            renderWith pretty [] ("evil */ } body { x" `commenting` display displayNone) `shouldBe`
                withBanner "\n{\n  display : none /* evil * / } body { x */;\n}\n\n"
