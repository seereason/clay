{-# LANGUAGE OverloadedStrings, GeneralizedNewtypeDeriving #-}
-- | Compositing and clipping: blend modes, isolation and clip-path.
module Clay.Effect
(
-- * Blend modes.

  BlendMode
, mixBlendMode
, backgroundBlendMode
, backgroundBlendModes
, blendNormal, blendMultiply, blendScreen, blendOverlay, blendDarken
, blendLighten, blendColorDodge, blendColorBurn, blendHardLight
, blendSoftLight, blendDifference, blendExclusion, blendHue
, blendSaturation, blendColor, blendLuminosity, blendPlusLighter

-- * Isolation.

, Isolation
, isolation
, isolate

-- * Clip path.

, ClipPath
, clipPath
, clipUrl
, clipInset
, clipCircle
, clipEllipse
, clipPolygon
, clipPathData
, GeometryBox
, clipBox
, clipShapeIn
, borderBoxEdge, paddingBoxEdge, contentBoxEdge, marginBoxEdge
, fillBoxEdge, strokeBoxEdge, viewBoxEdge
)
where

import Data.Text (Text)

import Clay.Background (Loc)
import Clay.Common
import Clay.Property
import Clay.Size
import Clay.Stylesheet

-------------------------------------------------------------------------------

-- | How an element's colours combine with what is behind it.  The names
-- have a @blend@ prefix because most of the keywords (@screen@,
-- @darken@, @color@, ...) are taken.
newtype BlendMode = BlendMode Value
  deriving (Val, Other, Normal, Inherit, Initial, Unset)

mixBlendMode :: BlendMode -> Css
mixBlendMode = key "mix-blend-mode"

backgroundBlendMode :: BlendMode -> Css
backgroundBlendMode = key "background-blend-mode"

-- | One blend mode per background layer; an empty list renders @normal@.
backgroundBlendModes :: [BlendMode] -> Css
backgroundBlendModes = key "background-blend-mode" . listOr "normal"

blendNormal, blendMultiply, blendScreen, blendOverlay, blendDarken
  , blendLighten, blendColorDodge, blendColorBurn, blendHardLight
  , blendSoftLight, blendDifference, blendExclusion, blendHue
  , blendSaturation, blendColor, blendLuminosity, blendPlusLighter :: BlendMode

blendNormal      = BlendMode "normal"
blendMultiply    = BlendMode "multiply"
blendScreen      = BlendMode "screen"
blendOverlay     = BlendMode "overlay"
blendDarken      = BlendMode "darken"
blendLighten     = BlendMode "lighten"
blendColorDodge  = BlendMode "color-dodge"
blendColorBurn   = BlendMode "color-burn"
blendHardLight   = BlendMode "hard-light"
blendSoftLight   = BlendMode "soft-light"
blendDifference  = BlendMode "difference"
blendExclusion   = BlendMode "exclusion"
blendHue         = BlendMode "hue"
blendSaturation  = BlendMode "saturation"
blendColor       = BlendMode "color"
blendLuminosity  = BlendMode "luminosity"
-- | Only for 'mixBlendMode'.
blendPlusLighter = BlendMode "plus-lighter"

-------------------------------------------------------------------------------

-- | Whether the element starts a new stacking context for blending.
newtype Isolation = Isolation Value
  deriving (Val, Other, Auto, Inherit, Initial, Unset)

isolation :: Isolation -> Css
isolation = key "isolation"

isolate :: Isolation
isolate = Isolation "isolate"

-------------------------------------------------------------------------------

-- | The region of an element that is painted.
newtype ClipPath = ClipPath Value
  deriving (Val, Other, None, Inherit, Initial, Unset)

clipPath :: ClipPath -> Css
clipPath = key "clip-path"

-- | A reference to an SVG @\<clipPath\>@ element.  The url is data.
clipUrl :: Text -> ClipPath
clipUrl u = ClipPath ("url(" <> value (literal u) <> ")")

-- | @inset(top right bottom left)@.
clipInset :: Size a -> Size a -> Size a -> Size a -> ClipPath
clipInset t r b l = ClipPath ("inset(" <> value t <> " " <> value r <> " " <> value b <> " " <> value l <> ")")

-- | @circle(radius at position)@.
clipCircle :: Loc l => Size a -> l -> ClipPath
clipCircle r l = ClipPath ("circle(" <> value r <> " at " <> value l <> ")")

-- | @ellipse(rx ry at position)@.
clipEllipse :: Loc l => Size a -> Size b -> l -> ClipPath
clipEllipse rx ry l = ClipPath ("ellipse(" <> value rx <> " " <> value ry <> " at " <> value l <> ")")

-- | @polygon(x y, ...)@.
clipPolygon :: [(Size a, Size b)] -> ClipPath
clipPolygon ps = ClipPath ("polygon(" <> value (map (\(x, y) -> value x <> " " <> value y) ps) <> ")")

-- | @path(\"...\")@, with SVG path data.
clipPathData :: Text -> ClipPath
clipPathData d = ClipPath ("path(" <> value (literal d) <> ")")

-- | A reference box for clip-path.
newtype GeometryBox = GeometryBox Value
  deriving (Val, Other)

borderBoxEdge, paddingBoxEdge, contentBoxEdge, marginBoxEdge
  , fillBoxEdge, strokeBoxEdge, viewBoxEdge :: GeometryBox
borderBoxEdge  = GeometryBox "border-box"
paddingBoxEdge = GeometryBox "padding-box"
contentBoxEdge = GeometryBox "content-box"
marginBoxEdge  = GeometryBox "margin-box"
fillBoxEdge    = GeometryBox "fill-box"
strokeBoxEdge  = GeometryBox "stroke-box"
viewBoxEdge    = GeometryBox "view-box"

-- | Clip to a reference box.
clipBox :: GeometryBox -> ClipPath
clipBox = ClipPath . value

-- | A basic shape positioned in a reference box.
clipShapeIn :: ClipPath -> GeometryBox -> ClipPath
clipShapeIn (ClipPath s) b = ClipPath (s <> " " <> value b)
