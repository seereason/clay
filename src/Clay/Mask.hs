{-# LANGUAGE
    OverloadedStrings
  , FlexibleInstances
  , GeneralizedNewtypeDeriving
  #-}
module Clay.Mask
(
-- * Generic mask property.

  Mask (mask)

-- * The mask-composite.

, MaskComposite
, compositeAdd, compositeSubtract, compositeIntersect, compositeExclude
, maskComposite
, maskComposites

-- * The mask-position.

, maskPosition
, maskPositions

-- * The mask-size.

, maskSize
, maskSizes

-- * The mask-repeat.

, maskRepeat
, maskRepeats

-- * The mask-origin.

, maskOrigin
, maskOrigins

-- * The mask-clip.

, maskClip
, maskClips

-- * The mask-image.

, maskImage
, maskImages

)
where

import Clay.Background
import Clay.Common
import Clay.Property
import Clay.Stylesheet

-- | Mask properties are written with the @-webkit-@ prefix as well,
-- which Chrome needed until version 120 and Safari until 15.4.  The
-- @-moz-@, @-ms-@ and @-o-@ forms never existed.
pkey :: Val a => Prefixed -> a -> Css
pkey k = prefixed (webkit <> k)

-------------------------------------------------------------------------------

-- | We implement the generic mask property as a type class that accepts
-- multiple value types. This allows us to combine different mask aspects into
-- a shorthand syntax.

class Val a => Mask a where
  mask :: a -> Css
  mask = pkey "mask"

instance Mask a => Mask [a]
instance (Mask a, Mask b) => Mask (a, b)

instance Mask MaskComposite
instance Mask BackgroundPosition
instance Mask BackgroundSize
instance Mask BackgroundRepeat
instance Mask BackgroundOrigin
instance Mask BackgroundClip
instance Mask BackgroundImage

-------------------------------------------------------------------------------

newtype MaskComposite = MaskComposite Value
  deriving (Val, Other, Inherit, None)

-- | The compositing operators of @mask-composite@.  They are named
-- with a prefix because 'subtract' is in the Prelude.
compositeAdd, compositeSubtract, compositeIntersect, compositeExclude :: MaskComposite

compositeAdd       = other "add"
compositeSubtract  = other "subtract"
compositeIntersect = other "intersect"
compositeExclude   = other "exclude"

-- | Unprefixed only: @-webkit-mask-composite@ takes the old Porter-Duff
-- keywords, not these.
maskComposite :: MaskComposite -> Css
maskComposite = key "mask-composite"

maskComposites :: [MaskComposite] -> Css
maskComposites = key "mask-composite"

-------------------------------------------------------------------------------

maskPosition :: BackgroundPosition -> Css
maskPosition = pkey "mask-position"

maskPositions :: [BackgroundPosition] -> Css
maskPositions = pkey "mask-position"

-------------------------------------------------------------------------------

maskSize :: BackgroundSize -> Css
maskSize = pkey "mask-size"

maskSizes :: [BackgroundSize] -> Css
maskSizes = pkey "mask-size"

-------------------------------------------------------------------------------

maskRepeat :: BackgroundRepeat -> Css
maskRepeat = pkey "mask-repeat"

maskRepeats :: [BackgroundRepeat] -> Css
maskRepeats = pkey "mask-repeat"

-------------------------------------------------------------------------------

maskImage :: BackgroundImage -> Css
maskImage = pkey "mask-image"

maskImages :: [BackgroundImage] -> Css
maskImages = pkey "mask-image"

-------------------------------------------------------------------------------

maskOrigin :: BackgroundOrigin -> Css
maskOrigin = pkey "mask-origin"

maskOrigins :: [BackgroundOrigin] -> Css
maskOrigins = pkey "mask-origin"

-------------------------------------------------------------------------------

maskClip :: BackgroundClip -> Css
maskClip = pkey "mask-clip"

maskClips :: [BackgroundClip] -> Css
maskClips = pkey "mask-clip"

-------------------------------------------------------------------------------


