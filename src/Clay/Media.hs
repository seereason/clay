{-# LANGUAGE GeneralizedNewtypeDeriving, OverloadedStrings #-}
module Clay.Media
(

-- * Media types.

  all, screen, print

-- ** Deprecated.

-- | These media types were deprecated by Media Queries 4.
, aural, braille, handheld, projection, tty, tv, embossed

-- * Geometrical features.

, width, minWidth, maxWidth, height, minHeight, maxHeight, deviceWidth
, minDeviceWidth, maxDeviceWidth, deviceHeight, minDeviceHeight
, maxDeviceHeight

-- * Aspect ratio features.

, aspectRatio, minAspectRatio, maxAspectRatio, deviceAspectRatio
, minDeviceAspectRatio, maxDeviceAspectRatio

-- * Color related features.

, color, monochrome, scan, grid
, minColor, maxColor, colorIndex, minColorIndex, maxColorIndex, minMonochrome
, maxMonochrome

-- * Resolution related features.

, resolution, minResolution, maxResolution

-- * Resolution value type.

, Resolution
, dpi
, dpcm
, dppx

-- * Preference related features.

, prefersColorScheme
, prefersReducedMotion
, prefersContrast
, forcedColors

-- ** Preference related values.

, ColorScheme
, light
, dark
, Contrast
, noPreference
, more
, less
, customContrast

-- * Interaction features.

, hover
, anyHover
, pointer
, anyPointer
, Pointer
, pointerNone
, coarse
, fine

-- * Range syntax and "or".

, atLeast
, atMost
, above
, below
, between
, orFeatures
)

where

import Data.Text (Text, pack)
import Data.Monoid

import Clay.Common hiding (all)
import Clay.Size
import Clay.Property
import Clay.Stylesheet

import Prelude hiding (all, print)

-------------------------------------------------------------------------------

all, aural, braille, handheld, print, projection
  , screen, tty, tv, embossed :: MediaType

-- | Suitable for all devices.
all        = MediaType "all"
aural      = MediaType "aural"
braille    = MediaType "braille"
handheld   = MediaType "handheld"
-- | Intended primarily for printed material or in a print layout.
print      = MediaType "print"
projection = MediaType "projection"
-- | Intended primarily for screen-based devices.
screen     = MediaType "screen"
tty        = MediaType "tty"
tv         = MediaType "tv"
embossed   = MediaType "embossed"

-------------------------------------------------------------------------------

with :: Val a => Text -> a -> Feature
with f v = Feature f (Just (value v))

without :: Text -> Feature
without f = Feature f Nothing

width, minWidth, maxWidth, height, minHeight, maxHeight, deviceWidth
  , minDeviceWidth, maxDeviceWidth, deviceHeight, minDeviceHeight
  , maxDeviceHeight :: Size LengthUnit -> Feature

width           = with "width"
minWidth        = with "min-width"
maxWidth        = with "max-width"
height          = with "height"
minHeight       = with "min-height"
maxHeight       = with "max-height"
deviceWidth     = with "device-width"
minDeviceWidth  = with "min-device-width"
maxDeviceWidth  = with "max-device-width"
deviceHeight    = with "device-height"
minDeviceHeight = with "min-device-height"
maxDeviceHeight = with "max-device-height"

aspectRatio, minAspectRatio, maxAspectRatio, deviceAspectRatio
  , minDeviceAspectRatio, maxDeviceAspectRatio :: (Integer, Integer) -> Feature

aspectRatio          (x, y) = with "aspect-ratio"            (value x <> "/" <> value y)
minAspectRatio       (x, y) = with "min-aspect-ratio"        (value x <> "/" <> value y)
maxAspectRatio       (x, y) = with "max-aspect-ratio"        (value x <> "/" <> value y)
deviceAspectRatio    (x, y) = with "device-aspect-ratio"     (value x <> "/" <> value y)
minDeviceAspectRatio (x, y) = with "min-device-aspect-ratio" (value x <> "/" <> value y)
maxDeviceAspectRatio (x, y) = with "max-device-aspect-ratio" (value x <> "/" <> value y)

color, monochrome, scan, grid :: Feature

color      = without "color"
monochrome = without "monochrome"
scan       = without "scan"
grid       = without "grid"

minColor, maxColor, colorIndex, minColorIndex, maxColorIndex, minMonochrome
  , maxMonochrome :: Integer -> Feature

minColor      = with "min-color"
maxColor      = with "max-color"
colorIndex    = with "color-index"
minColorIndex = with "min-color-index"
maxColorIndex = with "max-color-index"
minMonochrome = with "min-monochrome"
maxMonochrome = with "max-monochrome"

resolution, minResolution, maxResolution :: Val a => a -> Feature

resolution    = with "resolution"
minResolution = with "min-resolution"
maxResolution = with "max-resolution"

-------------------------------------------------------------------------------

newtype Resolution = Resolution Value
  deriving (Val, Other)

-- | Resolutions are numbers, not just whole numbers: @dppx 1.5@.

dpi, dpcm, dppx :: Number -> Resolution
dpi  i = Resolution (value (cssNumberText i <> "dpi"))
dpcm i = Resolution (value (cssNumberText i <> "dpcm"))
dppx i = Resolution (value (cssNumberText i <> "dppx"))

-------------------------------------------------------------------------------

-- | Feature detecting whether user prefers light or dark color scheme.
prefersColorScheme :: ColorScheme -> Feature
prefersColorScheme = with "prefers-color-scheme"

-- | A color scheme preferred by a user.
newtype ColorScheme = ColorScheme Value
  deriving (Val, Other)

-- | User indicates that they prefer a light theme with their interface,
-- or that they have not indicated a preference.
light :: ColorScheme
light = ColorScheme (value (pack "light"))

-- | User indicates that they prefer a dark theme with their interface.
dark :: ColorScheme
dark = ColorScheme (value (pack "dark"))

-------------------------------------------------------------------------------

-- | Whether the user asked the system to minimize motion:
-- @prefersReducedMotion True@ is @(prefers-reduced-motion: reduce)@.
prefersReducedMotion :: Bool -> Feature
prefersReducedMotion b = with "prefers-reduced-motion" (if b then "reduce" else "no-preference" :: Value)

-- | The contrast the user asked for.
prefersContrast :: Contrast -> Feature
prefersContrast = with "prefers-contrast"

newtype Contrast = Contrast Value
  deriving (Val, Other)

noPreference, more, less, customContrast :: Contrast
noPreference   = Contrast "no-preference"
more           = Contrast "more"
less           = Contrast "less"
customContrast = Contrast "custom"

-- | Whether the browser is forcing a limited colour palette, as in
-- Windows high contrast mode: @forcedColors True@ is
-- @(forced-colors: active)@.
forcedColors :: Bool -> Feature
forcedColors b = with "forced-colors" (if b then "active" else "none" :: Value)

-- | Whether the primary input can hover: @hover True@ is
-- @(hover: hover)@, @hover False@ @(hover: none)@.  'anyHover' asks
-- whether any input can.
hover, anyHover :: Bool -> Feature
hover    b = with "hover"     (if b then "hover" else "none" :: Value)
anyHover b = with "any-hover" (if b then "hover" else "none" :: Value)

-- | How accurate the primary pointing device is; 'anyPointer' asks
-- about any of them.
pointer, anyPointer :: Pointer -> Feature
pointer    = with "pointer"
anyPointer = with "any-pointer"

newtype Pointer = Pointer Value
  deriving (Val, Other)

pointerNone, coarse, fine :: Pointer
pointerNone = Pointer "none"
coarse      = Pointer "coarse"
fine        = Pointer "fine"

-------------------------------------------------------------------------------

-- | Range features in Media Queries 4 syntax.  The first argument names a
-- range feature such as @\"width\"@ or @\"resolution\"@:
-- @atLeast \"width\" (px 600)@ is @(width >= 600px)@.
atLeast, atMost, above, below :: Val a => Text -> a -> Feature
atLeast = range ">="
atMost  = range "<="
above   = range ">"
below   = range "<"

range :: Val a => Text -> Text -> a -> Feature
range op f v = FeatureRange (value f <> " " <> value op <> " " <> value v)

-- | An inclusive range: @between (px 400) \"width\" (px 800)@ is
-- @(400px <= width <= 800px)@.
between :: Val a => a -> Text -> a -> Feature
between lo f hi = FeatureRange (value lo <> " <= " <> value f <> " <= " <> value hi)

-- | Any of the features: @orFeatures [hover True, pointer fine]@ is
-- @((hover: hover) or (pointer: fine))@.
orFeatures :: [Feature] -> Feature
orFeatures = FeatureOr
