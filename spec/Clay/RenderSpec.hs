{-# LANGUAGE OverloadedStrings #-}
module Clay.RenderSpec where

import Clay.Render (htmlInline, withBanner)
import Test.Hspec
import Clay
import qualified Clay.Media
import qualified Clay.Filter as Filter
import Clay.Property (quote)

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
        it "keeps a property written after a query after it" $ do
            let css = "a" ? do color red
                               query Clay.Media.all [] (color blue)
                               color green
            renderWith compact [] css `shouldBe`
                "a{color:#ff0000}@media all{a{color:#0000ff}}a{color:#008000}"
        it "keeps a property written after a nested rule after it" $ do
            let css = "a" ? do color red
                               "b" ? color blue
                               color green
                               marginTop nil
            renderWith compact [] css `shouldBe`
                "a{color:#ff0000}a b{color:#0000ff}a{color:#008000;margin-top:0}"
        it "renders a scope with no leading properties" $ do
            let css = "a" ? do "b" ? color blue
                               color green
            renderWith compact [] css `shouldBe`
                "a b{color:#0000ff}a{color:#008000}"
        it "still puts @import before other rules" $ do
            let css = do p ? color blue
                         importUrl "a.css"
            renderWith compact [] css `shouldBe`
                "@import url(\"a.css\");p{color:#0000ff}"
        it "quotes and escapes the @import url" $ do
            renderWith compact [] (importUrl "a\").css") `shouldBe`
                "@import url(\"a\\\").css\");"
        it "moves an @import out of a nested rule and a query" $ do
            let css = do p ? do color blue
                                importUrl "a.css"
                         query Clay.Media.screen [] (importUrl "b.css")
            renderWith compact [] css `shouldBe`
                "@import url(\"a.css\");@import url(\"b.css\");p{color:#0000ff}@media screen{}"
    describe "escaping" $ do
        it "escapes byClass names" $ do
            renderWith compact [] (star # byClass "md:flex" ? color red) `shouldBe`
                ".md\\:flex{color:#ff0000}"
        it "escapes a leading digit in byId names" $ do
            renderWith compact [] (star # byId "2col" ? color red) `shouldBe`
                "#\\32 col{color:#ff0000}"
        it "escapes a lone dash in byId names" $ do
            renderWith compact [] (star # byId "-" ? color red) `shouldBe`
                "#\\-{color:#ff0000}"
        it "treats ident as data" $ do
            renderWith compact [] (star # byClass (ident "a\\b") ? color red) `shouldBe`
                ".a\\\\b{color:#ff0000}"
        it "passes escapes in pre-escaped identifiers through" $ do
            renderWith compact [] (star # byClass (preEscapedIdent "md\\:flex") ? color red) `shouldBe`
                ".md\\:flex{color:#ff0000}"
        it "escapes syntax in pre-escaped identifiers" $ do
            renderWith compact [] (star # byClass (preEscapedIdent "a{b") ? color red) `shouldBe`
                ".a\\{b{color:#ff0000}"
        it "escapes a leading digit in pre-escaped identifiers" $ do
            renderWith compact [] (star # byClass (preEscapedIdent "2col") ? color red) `shouldBe`
                ".\\32 col{color:#ff0000}"
        it "keeps a trailing hex escape from absorbing a combinator" $ do
            renderWith compact [] (star # byClass (preEscapedIdent "\\31") Clay.** p ? color red) `shouldBe`
                ".\\31  p{color:#ff0000}"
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
    describe "string literals" $ do
        let renders lit txt = renderWith compact [] (content (stringContent lit)) `shouldBe` txt
        it "treats a string literal as data" $
            "\\f101" `renders` "{content:\"\\\\f101\"}"
        it "treats literal as data" $
            literal "a\\b" `renders` "{content:\"a\\\\b\"}"
        it "escapes quotes and a trailing backslash in data" $
            "My \"F\\" `renders` "{content:\"My \\\"F\\\\\"}"
        it "escapes newlines in data" $
            "a\nb" `renders` "{content:\"a\\a b\"}"
        it "passes escapes in pre-escaped source through" $
            preEscapedLiteral "\\26 B\\\"" `renders` "{content:\"\\26 B\\\"\"}"
        it "terminates a trailing hex escape in source" $
            preEscapedLiteral "\\f101" `renders` "{content:\"\\f101 \"}"
        it "keeps a hex escape intact when concatenated" $
            (preEscapedLiteral "\\f101" <> "a") `renders` "{content:\"\\f101 a\"}"
        it "repairs a bare quote, newline and trailing backslash in source" $
            preEscapedLiteral "a\"b\nc\\" `renders` "{content:\"a\\\"b\\a c\\\\\"}"
    describe "strings in other contexts" $ do
        let renders css txt = renderWith compact [] css `shouldBe` txt
        it "quote escapes its argument fully" $
            quote "a\"b\\c\nd" `shouldBe` "\"a\\\"b\\\\c\\a d\""
        it "treats font families as data" $
            fontFamily ["My \"F\\"] [] `renders` "{font-family:\"My \\\"F\\\\\"}"
        it "treats font families in the font shorthand as data" $
            font (Required (px 14) Nothing ["a\"b"] [serif]) `renders` "{font:14px \"a\\\"b\",serif}"
        it "treats background urls as data" $
            backgroundImage (url "a\")b.png") `renders` "{background-image:url(\"a\\\")b.png\")}"
        it "treats content urls as data" $
            content (urlContent "a\"b.png") `renders` "{content:url(\"a\\\"b.png\")}"
        it "treats list style image urls as data" $
            listStyleImage (imageUrl "a\"b.png") `renders` "{list-style-image:url(\"a\\\"b.png\")}"
        it "treats cursor urls as data" $
            cursor (cursorUrl "a\"b.cur" auto) `renders` "{cursor:url(\"a\\\"b.cur\"),auto}"
        it "chains cursor urls before the fallback keyword" $
            cursor (cursorUrl "a.svg" (cursorUrl "a.cur" pointer)) `renders` "{cursor:url(\"a.svg\"),url(\"a.cur\"),pointer}"
        it "treats filter urls as data" $
            Clay.filter (Filter.url "f.svg#a\")") `renders` "{-webkit-filter:url(\"f.svg#a\\\")\");-moz-filter:url(\"f.svg#a\\\")\");-ms-filter:url(\"f.svg#a\\\")\");-o-filter:url(\"f.svg#a\\\")\");filter:url(\"f.svg#a\\\")\")}"
        it "treats font-face urls as data" $
            fontFaceSrc [FontFaceSrcUrl "a\")b.woff" (Just WOFF)] `renders` "{src:url(\"a\\\")b.woff\")format(\"woff\")}"
    describe "comments" $ do
        it "stops a comment from closing early" $ do
            renderWith pretty [] ("evil */ } body { x" `commenting` display displayNone) `shouldBe`
                withBanner "\n{\n  display : none /* evil * / } body { x */;\n}\n\n"
