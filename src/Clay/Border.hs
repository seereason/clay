{-# LANGUAGE OverloadedStrings, GeneralizedNewtypeDeriving #-}
module Clay.Border
(
-- * Stroke type, used for border-style and outline-style.
  Stroke
, LineStyle
, solid, dotted, dashed, double, groove, ridge, inset, outset

-- * Text decoration lines.
, TextDecorationStyle
, wavy

-- * Border properties.

, border, borderTop, borderLeft, borderBottom, borderRight
, borderInline, borderInlineStart, borderInlineEnd
, borderBlock, borderBlockStart, borderBlockEnd
, borderColor4, borderColor, borderLeftColor, borderRightColor, borderTopColor, borderBottomColor
, borderStyle4, borderStyle, borderLeftStyle, borderRightStyle, borderTopStyle, borderBottomStyle
, borderWidth4, borderWidth, borderLeftWidth, borderRightWidth, borderTopWidth, borderBottomWidth

-- * Outline properties.

, outline
, outlineColor
, outlineStyle
, outlineWidth
, outlineOffset

-- * Border radius.

, borderRadius
, borderTopLeftRadius, borderTopRightRadius
, borderBottomLeftRadius, borderBottomRightRadius

-- * Collapsing borders model for a table
, BorderCollapse
, Collapse (collapse)
, separate
, borderCollapse
, borderSpacing, borderSpacing2
)
where

import Clay.Property
import Clay.Stylesheet
import Clay.Color
import Clay.Common
import Clay.Size
import Clay.Display

-- | A border or outline style.  @auto@ is only valid for outlines.

newtype Stroke = Stroke Value
  deriving (Val, Other, Inherit, Initial, Unset, Auto, None, Hidden)

-- | The style of a text decoration line: 'solid', 'double', 'dotted',
-- 'dashed' or 'wavy'.

newtype TextDecorationStyle = TextDecorationStyle Value
  deriving (Val, Other, Inherit, Initial, Unset)

-- | Line styles shared by borders, outlines and text decorations.

class LineStyle a where
  lineStyle :: Value -> a

instance LineStyle Stroke where lineStyle = Stroke
instance LineStyle TextDecorationStyle where lineStyle = TextDecorationStyle

solid, dotted, dashed, double :: LineStyle a => a

solid  = lineStyle "solid"
dotted = lineStyle "dotted"
dashed = lineStyle "dashed"
double = lineStyle "double"

-- | Only text decorations can be wavy.

wavy :: TextDecorationStyle
wavy = TextDecorationStyle "wavy"

-- | 3D border styles, which text decorations don't have.

groove, ridge, inset, outset :: Stroke

groove = Stroke "groove"
ridge  = Stroke "ridge"
inset  = Stroke "inset"
outset = Stroke "outset"

-------------------------------------------------------------------------------

border, borderTop, borderLeft, borderBottom, borderRight :: Size LengthUnit -> Stroke -> Color -> Css

-- | Logical border shorthands (see "Clay.Geometry").
borderInline, borderInlineStart, borderInlineEnd, borderBlock, borderBlockStart, borderBlockEnd :: Size LengthUnit -> Stroke -> Color -> Css
borderInline      a b c = key "border-inline"       (a ! b ! c)
borderInlineStart a b c = key "border-inline-start" (a ! b ! c)
borderInlineEnd   a b c = key "border-inline-end"   (a ! b ! c)
borderBlock       a b c = key "border-block"        (a ! b ! c)
borderBlockStart  a b c = key "border-block-start"  (a ! b ! c)
borderBlockEnd    a b c = key "border-block-end"    (a ! b ! c)

border        a b c = key "border"        (a ! b ! c)
borderTop     a b c = key "border-top"    (a ! b ! c)
borderLeft    a b c = key "border-left"   (a ! b ! c)
borderBottom  a b c = key "border-bottom" (a ! b ! c)
borderRight   a b c = key "border-right"  (a ! b ! c)

borderColor4 :: Color -> Color -> Color -> Color -> Css
borderColor4 a b c d = key "border-color" (a ! b ! c ! d)

borderColor, borderLeftColor, borderRightColor, borderTopColor, borderBottomColor :: Color -> Css

borderColor       = key "border-color"
borderLeftColor   = key "border-left-color"
borderRightColor  = key "border-right-color"
borderTopColor    = key "border-top-color"
borderBottomColor = key "border-bottom-color"

borderStyle4 :: Stroke -> Stroke -> Stroke -> Stroke -> Css
borderStyle4 a b c d = key "border-style" (a ! b ! c ! d)

borderStyle, borderLeftStyle, borderRightStyle, borderTopStyle, borderBottomStyle :: Stroke -> Css

borderStyle       = key "border-style"
borderLeftStyle   = key "border-left-style"
borderRightStyle  = key "border-right-style"
borderTopStyle    = key "border-top-style"
borderBottomStyle = key "border-bottom-style"

borderWidth4 :: Size LengthUnit -> Size LengthUnit -> Size LengthUnit -> Size LengthUnit -> Css
borderWidth4 a b c d = key "border-width" (a ! b ! c ! d)

borderWidth, borderLeftWidth, borderRightWidth, borderTopWidth, borderBottomWidth :: Size LengthUnit -> Css

borderWidth       = key "border-width"
borderLeftWidth   = key "border-left-width"
borderRightWidth  = key "border-right-width"
borderTopWidth    = key "border-top-width"
borderBottomWidth = key "border-bottom-width"

-------------------------------------------------------------------------------

-- | Outlines have no sides, unlike borders: there is no @outline-top@,
-- and @outline-color@, @outline-style@ and @outline-width@ take a single
-- value.
outline :: Stroke -> Size LengthUnit -> Color -> Css
outline a b c = key "outline" (a ! b ! c)

outlineColor :: Color -> Css
outlineColor = key "outline-color"

outlineStyle :: Stroke -> Css
outlineStyle = key "outline-style"

outlineWidth :: Size LengthUnit -> Css
outlineWidth = key "outline-width"

outlineOffset :: Size LengthUnit -> Css
outlineOffset = key "outline-offset"

-------------------------------------------------------------------------------

borderRadius :: Size a -> Size a -> Size a -> Size a -> Css
borderRadius a b c d = key "border-radius" (a ! b ! c ! d)

borderTopLeftRadius, borderTopRightRadius,
  borderBottomLeftRadius, borderBottomRightRadius :: Size a -> Size a -> Css

borderTopLeftRadius     a b = key "border-top-left-radius"     (a ! b)
borderTopRightRadius    a b = key "border-top-right-radius"    (a ! b)
borderBottomLeftRadius  a b = key "border-bottom-left-radius"  (a ! b)
borderBottomRightRadius a b = key "border-bottom-right-radius" (a ! b)

-------------------------------------------------------------------------------

{- newtype Collapse = Collapse Value
  deriving (Val, Initial, Inherit, Other)

collapseCollapse, collapseSeparate :: Collapse

collapseCollapse = Collapse "collapse"
collapseSeparate  = Collapse "separate" -}

{-  Due conflict with Visibility collapse
    Preferred just to add separate to Visibility
    Because (borderCollapse collapseCollapse) sounds bad -}

-- | @border-collapse@ takes only @collapse@ and @separate@.

newtype BorderCollapse = BorderCollapse Value
  deriving (Val, Other, Inherit, Initial, Unset)

-- | @collapse@ is a value of both @border-collapse@ and @visibility@.

class Collapse a where
  collapse :: a

instance Collapse BorderCollapse where collapse = BorderCollapse "collapse"
instance Collapse Visibility where collapse = other "collapse"

separate :: BorderCollapse
separate = BorderCollapse "separate"

borderCollapse :: BorderCollapse -> Css
borderCollapse = key "border-collapse"

borderSpacing :: Size a -> Css
borderSpacing a = key "border-spacing" a

borderSpacing2 :: Size a -> Size a -> Css
borderSpacing2 a b = key "border-spacing" (a ! b)
