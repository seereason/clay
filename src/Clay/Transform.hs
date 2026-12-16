{-# LANGUAGE OverloadedStrings, GeneralizedNewtypeDeriving #-}
module Clay.Transform
(

-- * The transform propery.

  Transformation
, transform
, transforms
, TransformStyle
, transformStyle
, flat
, preserve3d
, TransformBox
, transformBox
, transformContentBox
, transformBorderBox
, fillBox
, strokeBox
, viewBox
, transformOrigin

-- * Translating.

, translate
, translateX, translateY, translateZ
, translate3d

-- * Scaling.

, scale
, scaleX, scaleY, scaleZ
, scale3d

-- * Rotating.

, rotate
, rotateX, rotateY, rotateZ
, rotate3d

-- * Skewing.

, skew
, skewX, skewY

-- * Custom 3D transformations.

, perspective
, matrix
, matrix3d

-- * Individual transform properties.

, translateProperty
, rotateProperty
, rotateAxisProperty
, scaleProperty

-- * Perspective property.

, perspectiveProperty
, perspectiveOrigin
)
where

import Prelude hiding (Left, Right)

import Clay.Property
import Clay.Stylesheet
import Clay.Size
import Clay.Common

newtype Transformation = Transformation Value
  deriving (Val, None)

transform :: Transformation -> Css
transform = key "transform"

transforms :: [Transformation] -> Css
transforms xs = key "transform" (noCommas xs)

-------------------------------------------------------------------------------

newtype TransformStyle = TransformStyle Value
  deriving (Val, Inherit, Initial, Unset)

transformStyle :: TransformStyle -> Css
transformStyle = key "transform-style"

flat, preserve3d :: TransformStyle
flat = TransformStyle "flat"
preserve3d = TransformStyle "preserve-3d"

-------------------------------------------------------------------------------

newtype TransformBox = TransformBox Value
  deriving (Val, Inherit, Initial, Unset)

transformBox :: TransformBox -> Css
transformBox = key "transform-box"

transformContentBox, transformBorderBox, fillBox, strokeBox, viewBox :: TransformBox
transformContentBox = TransformBox "content-box"
transformBorderBox = TransformBox "border-box"
fillBox = TransformBox "fill-box"
strokeBox = TransformBox "stroke-box"
viewBox = TransformBox "view-box"

-------------------------------------------------------------------------------

transformOrigin :: [Size a] -> Css
transformOrigin = key "transform-origin" . noCommas

-------------------------------------------------------------------------------

scale :: Number -> Number -> Transformation
scale x y = Transformation ("scale(" <> value [x, y] <> ")")

scaleX, scaleY, scaleZ :: Number -> Transformation

scaleX x = Transformation ("scaleX(" <> value x <> ")")
scaleY y = Transformation ("scaleY(" <> value y <> ")")
scaleZ z = Transformation ("scaleZ(" <> value z <> ")")

scale3d :: Number -> Number -> Number -> Transformation
scale3d x y z = Transformation ("scale3d(" <> value [x, y, z] <> ")")

-------------------------------------------------------------------------------

rotate :: Angle a -> Transformation
rotate x = Transformation ("rotate(" <> value x <> ")")

rotateX, rotateY, rotateZ :: Angle a -> Transformation

rotateX x = Transformation ("rotateX(" <> value x <> ")")
rotateY y = Transformation ("rotateY(" <> value y <> ")")
rotateZ z = Transformation ("rotateZ(" <> value z <> ")")

rotate3d :: Number -> Number -> Number -> Angle a -> Transformation
rotate3d x y z a = Transformation ("rotate3d(" <> value [value x, value y, value z, value a] <> ")")

-------------------------------------------------------------------------------

translate :: Size a -> Size b -> Transformation
translate x y = Transformation ("translate(" <> value [value x, value y] <> ")")

-- | 'translateX' and 'translateY' take a length or a percentage of the
-- element's own size; 'translateZ' only a length.

translateX, translateY :: Size a -> Transformation
translateZ :: Size LengthUnit -> Transformation

translateX x = Transformation ("translateX(" <> value x <> ")")
translateY y = Transformation ("translateY(" <> value y <> ")")
translateZ z = Transformation ("translateZ(" <> value z <> ")")

translate3d :: Size a -> Size b -> Size LengthUnit -> Transformation
translate3d x y z = Transformation ("translate3d(" <> value [value x, value y, value z] <> ")")

-------------------------------------------------------------------------------

skew :: Angle a -> Angle a -> Transformation
skew x y = Transformation ("skew(" <> value [x, y] <> ")")

skewX, skewY :: Angle a -> Transformation

skewX x = Transformation ("skewX(" <> value x <> ")")
skewY y = Transformation ("skewY(" <> value y <> ")")

-------------------------------------------------------------------------------

-- | The @perspective()@ transform function, whose argument is the
-- distance from the viewer to the z=0 plane.  For the @perspective@
-- property use @key \"perspective\"@.
perspective :: Size LengthUnit -> Transformation
perspective p = Transformation ("perspective(" <> value p <> ")")

matrix :: Number -> Number -> Number -> Number -> Number -> Number -> Transformation
matrix u v w x y z = Transformation ("matrix(" <> value [ u, v, w, x, y, z ] <> ")")

matrix3d :: Number -> Number -> Number -> Number 
         -> Number -> Number -> Number -> Number
         -> Number -> Number -> Number -> Number
         -> Number -> Number -> Number -> Number
         -> Transformation
matrix3d w0 x0 y0 z0
         w1 x1 y1 z1
         w2 x2 y2 z2
         w3 x3 y3 z3 =
  Transformation ("matrix3d(" <> value
       [ w0, x0, y0, z0
       , w1, x1, y1, z1
       , w2, x2, y2, z2
       , w3, x3, y3, z3
       ] <> ")")


-------------------------------------------------------------------------------
-- The individual transform properties, applied before 'transform'.  Their
-- names end in Property because 'translate', 'rotate' and 'scale' are the
-- transform functions.

-- | The @translate@ property: @translateProperty (px 10) (pct 50)@.
translateProperty :: Size a -> Size b -> Css
translateProperty x y = key "translate" (value x <> " " <> value y)

-- | The @rotate@ property, about the z axis.
rotateProperty :: Angle a -> Css
rotateProperty = key "rotate"

-- | The @rotate@ property about an axis: @rotateAxisProperty 0 1 0 (deg
-- 45)@ is @rotate: 0 1 0 45deg@.
rotateAxisProperty :: Number -> Number -> Number -> Angle a -> Css
rotateAxisProperty x y z a = key "rotate" (value x <> " " <> value y <> " " <> value z <> " " <> value a)

-- | The @scale@ property, horizontal and vertical factors.
scaleProperty :: Number -> Number -> Css
scaleProperty x y = key "scale" (value x <> " " <> value y)

-------------------------------------------------------------------------------

-- | The @perspective@ property, giving 3D children depth; @none@ for
-- none.  ('perspective' is the transform function.)
perspectiveProperty :: Size LengthUnit -> Css
perspectiveProperty = key "perspective"

-- | Where the viewer is for 'perspectiveProperty'.
perspectiveOrigin :: Size a -> Size b -> Css
perspectiveOrigin x y = key "perspective-origin" (value x <> " " <> value y)
