{-# LANGUAGE
    OverloadedStrings
  , GeneralizedNewtypeDeriving
  , FlexibleInstances
  #-}
module Clay.Font
(

-- * Generic font property.

  Font (font)
, Optional (..)
, Required (..)

-- * Color.

, fontColor
, color

-- * Font-family.

, fontFamily
, sansSerif
, serif
, monospace
, cursive
, fantasy
, systemUi, uiSerif, uiSansSerif, uiMonospace, uiRounded
, emojiFamily, mathFamily, fangsong

-- * Font-size.

, FontSize
, fontSize
, fontSizeCustom
, xxSmall, xSmall, small, medium, large, xLarge, xxLarge, smaller, larger

-- * Font-style

, FontStyle
, fontStyle
, italic, oblique

-- * Font-variant.

, FontVariant
, fontVariant
, smallCaps
, allSmallCaps, petiteCaps, allPetiteCaps, unicase, titlingCaps
, fontVariantCaps

-- * Font-variant longhands.

, FontVariantNumeric
, fontVariantNumeric
, liningNums, oldstyleNums, proportionalNums, tabularNums
, diagonalFractions, stackedFractions, ordinal, slashedZero
, FontVariantLigatures
, fontVariantLigatures
, commonLigatures, noCommonLigatures, discretionaryLigatures
, noDiscretionaryLigatures, historicalLigatures, noHistoricalLigatures
, contextual, noContextual
, FontVariantPosition
, fontVariantPosition
, positionSub, positionSuper
, FontVariantEastAsian
, fontVariantEastAsian
, jis78, jis83, jis90, jis04, simplified, traditional
, eastAsianFullWidth, eastAsianProportionalWidth, eastAsianRuby

-- * Font feature and variation settings.

, fontFeatureSettings
, fontVariationSettings

-- * Font-weight

, FontWeight
, fontWeight
, bold, bolder, lighter
, weight

-- * Named fonts.

, NamedFont
, caption, icon, menu, messageBox, smallCaption, statusBar

-- * Line-height.

, lineHeight
)
where

import Control.Applicative
import Data.Text (pack, Text)
import Data.Monoid
import Prelude hiding (Left, Right)

import Clay.Color
import Clay.Common
import Clay.Property
import Clay.Stylesheet
import Clay.Size

-- | We implement the generic font property as a type class that accepts
-- multiple value types. This allows us to combine different font aspects into
-- a shorthand syntax. Fonts require a mandatory part and have a optional a
-- part.
--
-- <http://www.w3.org/TR/css3-fonts/#font-prop>

class Val a => Font a where
  font :: a -> Css
  font = key "font"

data Optional =
  Optional
  (Maybe FontWeight)
  (Maybe FontVariant)
  (Maybe FontStyle)

instance Val Optional where
  value (Optional a b c) = value (a ! b ! c)

data Required a =
  Required
  (Size a)
  (Maybe (Size a))
  [Text]
  [GenericFontFamily]

instance Val (Required a) where
  value (Required a mb c d) = size <> " " <> families
    where size = maybe (value a) (\b -> value a <> "/" <> value b) mb
          families = value (map (value . literal) c ++ map value d)

instance Font (          Required a)
instance Font (Optional, Required a)

-- | A system font keyword on its own, such as @font smallCaption@.  The
-- names 'caption', 'icon' and 'menu' are also HTML elements, so "Clay"
-- does not re-export them: use @font Clay.Font.caption@.
instance Font NamedFont

-------------------------------------------------------------------------------

-- | An alias for color.

fontColor :: Color -> Css
fontColor = key "color"

color :: Color -> Css
color = key "color"

-------------------------------------------------------------------------------

-- | The five generic font families.
--
-- <http://www.w3.org/TR/css3-fonts/#generic-font-families>.

newtype GenericFontFamily = GenericFontFamily Value
  deriving (Val, Inherit, Initial, Unset, Other)

sansSerif, serif, monospace, cursive, fantasy, systemUi, uiSerif, uiSansSerif
  , uiMonospace, uiRounded, emojiFamily, mathFamily, fangsong :: GenericFontFamily

-- | The newer generic families.  @emoji@ and @math@ are 'emojiFamily'
-- and 'mathFamily', since @math@ is an element.
systemUi    = GenericFontFamily "system-ui"
uiSerif     = GenericFontFamily "ui-serif"
uiSansSerif = GenericFontFamily "ui-sans-serif"
uiMonospace = GenericFontFamily "ui-monospace"
uiRounded   = GenericFontFamily "ui-rounded"
emojiFamily = GenericFontFamily "emoji"
mathFamily  = GenericFontFamily "math"
fangsong    = GenericFontFamily "fangsong"

sansSerif = GenericFontFamily "sans-serif"
serif     = GenericFontFamily "serif"
monospace = GenericFontFamily "monospace"
cursive   = GenericFontFamily "cursive"
fantasy   = GenericFontFamily "fantasy"

-- | The `fontFamily` style rules takes to lists of font families: zero or more
-- custom font-families and preferably one or more generic font families.

fontFamily :: [Text] -> [GenericFontFamily] -> Css
fontFamily a b = key "font-family" $
  let sep = if null a || null b then "" else ", "
   in value (literal <$> a) <> sep <> value b

-------------------------------------------------------------------------------

newtype FontSize = FontSize Value
  deriving (Val, Inherit, Initial, Unset, Other)

xxSmall, xSmall, small, medium, large, xLarge, xxLarge, smaller, larger :: FontSize

xxSmall = FontSize "xx-small"
xSmall  = FontSize "x-small"
small   = FontSize "small"
medium  = FontSize "medium"
large   = FontSize "large"
xLarge  = FontSize "x-large"
xxLarge = FontSize "xx-large"
smaller = FontSize "smaller"
larger  = FontSize "larger"

fontSize :: Size a -> Css
fontSize = key "font-size"

fontSizeCustom :: FontSize -> Css
fontSizeCustom = key "font-size"

-------------------------------------------------------------------------------

newtype FontStyle = FontStyle Value
  deriving (Val, Inherit, Normal, Other)

italic, oblique :: FontStyle

italic = FontStyle "italic"
oblique = FontStyle "oblique"

fontStyle :: FontStyle -> Css
fontStyle = key "font-style"

-------------------------------------------------------------------------------

newtype FontVariant = FontVariant Value
  deriving (Val, Inherit, Normal, Other)

smallCaps, allSmallCaps, petiteCaps, allPetiteCaps, unicase, titlingCaps :: FontVariant
smallCaps     = FontVariant "small-caps"
allSmallCaps  = FontVariant "all-small-caps"
petiteCaps    = FontVariant "petite-caps"
allPetiteCaps = FontVariant "all-petite-caps"
unicase       = FontVariant "unicase"
titlingCaps   = FontVariant "titling-caps"

fontVariant :: FontVariant -> Css
fontVariant = key "font-variant"

-- | The @font-variant-caps@ longhand.
fontVariantCaps :: FontVariant -> Css
fontVariantCaps = key "font-variant-caps"

-- | Numeric glyph variants; several may be combined.  An empty list
-- renders @normal@.
newtype FontVariantNumeric = FontVariantNumeric Value
  deriving (Val, Other, Inherit, Initial, Unset)

fontVariantNumeric :: [FontVariantNumeric] -> Css
fontVariantNumeric [] = key "font-variant-numeric" ("normal" :: Value)
fontVariantNumeric xs = key "font-variant-numeric" (noCommas xs)

liningNums, oldstyleNums, proportionalNums, tabularNums, diagonalFractions
  , stackedFractions, ordinal, slashedZero :: FontVariantNumeric
liningNums        = FontVariantNumeric "lining-nums"
oldstyleNums      = FontVariantNumeric "oldstyle-nums"
proportionalNums  = FontVariantNumeric "proportional-nums"
tabularNums       = FontVariantNumeric "tabular-nums"
diagonalFractions = FontVariantNumeric "diagonal-fractions"
stackedFractions  = FontVariantNumeric "stacked-fractions"
ordinal           = FontVariantNumeric "ordinal"
slashedZero       = FontVariantNumeric "slashed-zero"

-- | Ligatures and contextual forms; several may be combined.  An empty
-- list renders @normal@; @fontVariantLigatures [none]@ renders none.
newtype FontVariantLigatures = FontVariantLigatures Value
  deriving (Val, Other, None, Normal, Inherit, Initial, Unset)

fontVariantLigatures :: [FontVariantLigatures] -> Css
fontVariantLigatures [] = key "font-variant-ligatures" ("normal" :: Value)
fontVariantLigatures xs = key "font-variant-ligatures" (noCommas xs)

commonLigatures, noCommonLigatures, discretionaryLigatures, noDiscretionaryLigatures
  , historicalLigatures, noHistoricalLigatures, contextual, noContextual :: FontVariantLigatures
commonLigatures          = FontVariantLigatures "common-ligatures"
noCommonLigatures        = FontVariantLigatures "no-common-ligatures"
discretionaryLigatures   = FontVariantLigatures "discretionary-ligatures"
noDiscretionaryLigatures = FontVariantLigatures "no-discretionary-ligatures"
historicalLigatures      = FontVariantLigatures "historical-ligatures"
noHistoricalLigatures    = FontVariantLigatures "no-historical-ligatures"
contextual               = FontVariantLigatures "contextual"
noContextual             = FontVariantLigatures "no-contextual"

-- | Subscript and superscript glyphs.
newtype FontVariantPosition = FontVariantPosition Value
  deriving (Val, Other, Normal, Inherit, Initial, Unset)

fontVariantPosition :: FontVariantPosition -> Css
fontVariantPosition = key "font-variant-position"

positionSub, positionSuper :: FontVariantPosition
positionSub   = FontVariantPosition "sub"
positionSuper = FontVariantPosition "super"

-- | East Asian glyph variants; several may be combined.  An empty list
-- renders @normal@.
newtype FontVariantEastAsian = FontVariantEastAsian Value
  deriving (Val, Other, Inherit, Initial, Unset)

fontVariantEastAsian :: [FontVariantEastAsian] -> Css
fontVariantEastAsian [] = key "font-variant-east-asian" ("normal" :: Value)
fontVariantEastAsian xs = key "font-variant-east-asian" (noCommas xs)

jis78, jis83, jis90, jis04, simplified, traditional, eastAsianFullWidth, eastAsianProportionalWidth
  , eastAsianRuby :: FontVariantEastAsian
jis78             = FontVariantEastAsian "jis78"
jis83             = FontVariantEastAsian "jis83"
jis90             = FontVariantEastAsian "jis90"
jis04             = FontVariantEastAsian "jis04"
simplified        = FontVariantEastAsian "simplified"
traditional       = FontVariantEastAsian "traditional"
eastAsianFullWidth         = FontVariantEastAsian "full-width"
eastAsianProportionalWidth = FontVariantEastAsian "proportional-width"
-- | @ruby@ (the name is taken by the element).
eastAsianRuby     = FontVariantEastAsian "ruby"

-------------------------------------------------------------------------------

-- | OpenType features by tag and value: @fontFeatureSettings [(\"liga\",
-- 0), (\"tnum\", 1)]@ renders @\"liga\" 0, \"tnum\" 1@.  An empty list
-- renders @normal@.
fontFeatureSettings :: [(Text, Integer)] -> Css
fontFeatureSettings [] = key "font-feature-settings" ("normal" :: Value)
fontFeatureSettings fs = key "font-feature-settings" (intercalate ", " [value (literal t) <> " " <> value n | (t, n) <- fs])

-- | Variable font axes by tag and value: @fontVariationSettings
-- [(\"wght\", 450)]@.  An empty list renders @normal@.
fontVariationSettings :: [(Text, Number)] -> Css
fontVariationSettings [] = key "font-variation-settings" ("normal" :: Value)
fontVariationSettings fs = key "font-variation-settings" (intercalate ", " [value (literal t) <> " " <> value n | (t, n) <- fs])

-------------------------------------------------------------------------------

newtype FontWeight = FontWeight Value
  deriving (Val, Inherit, Normal, Other)

bold, bolder, lighter :: FontWeight

bold    = FontWeight "bold"
bolder  = FontWeight "bolder"
lighter = FontWeight "lighter"

weight :: Integer -> FontWeight
weight i = FontWeight (value (pack (show i)))

fontWeight :: FontWeight -> Css
fontWeight = key "font-weight"

-------------------------------------------------------------------------------

newtype NamedFont = NamedFont Value
  deriving (Val, Other)

caption, icon, menu, messageBox, smallCaption, statusBar :: NamedFont

caption      = NamedFont "caption"
icon         = NamedFont "icon"
menu         = NamedFont "menu"
messageBox   = NamedFont "message-box"
smallCaption = NamedFont "small-caption"
statusBar    = NamedFont "status-bar"

-------------------------------------------------------------------------------

lineHeight :: Size a -> Css
lineHeight = key "line-height"

