{-# LANGUAGE OverloadedStrings, GeneralizedNewtypeDeriving #-}
module Clay.FontFace
  ( FontFaceFormat (..)
  , FontFaceSrc (..)
  , fontFaceSrc
  , FontDisplay
  , fontDisplay
  , fontDisplayBlock, fontDisplaySwap, fontDisplayFallback, fontDisplayOptional
  , UnicodeRange
  , unicodeRange
  , codePoint
  , codeRange
  ) where

import Clay.Common (Auto, Other, call)
import Clay.Property (Prefixed (Plain), Value(Value), Val (value), noCommas, quote)
import Clay.Stylesheet (Css, key)

import Data.Char (toUpper)
import Data.Maybe (fromMaybe)
import Data.Text (Text, pack)
import Numeric (showHex)

-------------------------------------------------------------------------------

data FontFaceFormat
  = WOFF
  | WOFF2
  | TrueType
  | OpenType
  | EmbeddedOpenType
  | SVG
  deriving Show

-- | name of format according to CSS specification
formatName :: FontFaceFormat -> Text
formatName format = case format of
  WOFF             -> "woff"
  WOFF2            -> "woff2"
  TrueType         -> "truetype"
  OpenType         -> "opentype"
  EmbeddedOpenType -> "embedded-opentype"
  SVG              -> "svg"

-------------------------------------------------------------------------------

data FontFaceSrc
  = FontFaceSrcUrl Text (Maybe FontFaceFormat)
  | FontFaceSrcLocal Text
  deriving Show

instance Val FontFaceSrc where
  value src = Value $ Plain $ case src of
    FontFaceSrcLocal name      -> call "local" (quote name)
    FontFaceSrcUrl url mformat ->
      call "url" (quote url)
      <> fromMaybe "" (call "format" . quote . formatName <$> mformat)

-------------------------------------------------------------------------------

fontFaceSrc :: [FontFaceSrc] -> Css
fontFaceSrc = key "src"

-------------------------------------------------------------------------------

-- | How a font face is displayed while it loads.
newtype FontDisplay = FontDisplay Value
  deriving (Val, Other, Auto)

fontDisplay :: FontDisplay -> Css
fontDisplay = key "font-display"

fontDisplayBlock, fontDisplaySwap, fontDisplayFallback, fontDisplayOptional :: FontDisplay
fontDisplayBlock    = FontDisplay "block"
fontDisplaySwap     = FontDisplay "swap"
fontDisplayFallback = FontDisplay "fallback"
fontDisplayOptional = FontDisplay "optional"

-- | Code points a font face covers.
newtype UnicodeRange = UnicodeRange Value
  deriving (Val)

-- | A single code point: @codePoint 0x41@ is @U+41@.
codePoint :: Int -> UnicodeRange
codePoint c = UnicodeRange (Value (Plain ("U+" <> hex c)))

-- | An inclusive range: @codeRange 0 0xFF@ is @U+0-FF@.
codeRange :: Int -> Int -> UnicodeRange
codeRange a b = UnicodeRange (Value (Plain ("U+" <> hex a <> "-" <> hex b)))

hex :: Int -> Text
hex n = pack (map toUpper (showHex n ""))

unicodeRange :: [UnicodeRange] -> Css
unicodeRange = key "unicode-range" . map value
