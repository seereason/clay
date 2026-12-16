{-# LANGUAGE
    OverloadedStrings
  , FlexibleInstances
  , GeneralizedNewtypeDeriving
  #-}
module Clay.Background
(
-- * Generic background property.

  Background (background)

-- * The background-color.

, backgroundColor

-- * The background-position.

, BackgroundPosition
, backgroundPosition
, backgroundPositions
, placed
, positioned

-- * The background-size.

, BackgroundSize
, backgroundSize
, backgroundSizes
, contain, cover
, by

-- * The background-repeat.

, BackgroundRepeat
, backgroundRepeat
, backgroundRepeats
, repeat, space, round, noRepeat
, xyRepeat
, repeatX, repeatY

-- * The background-origin.

, BackgroundOrigin
, backgroundOrigin
, backgroundOrigins
, origin

-- * The background-clip.

, BackgroundClip
, backgroundClip
, backgroundClips
, boxClip

-- * The background-attachment.

, BackgroundAttachment
, backgroundAttachment
, backgroundAttachments
, attachFixed, attachScroll

-- * The background-image.

, BackgroundImage
, backgroundImage
, backgroundImages
, url

-- * Specifying sides.

, Side
, sideTop
, sideLeft
, sideRight
, sideBottom
, sideCenter
, sideMiddle

-- * Specifying directions and location.

, Direction
, straight
, angular

, Location
, Loc
, Val
, location
)
where

import Data.Text (Text)
import Data.Monoid
import Prelude hiding (repeat, round)

import Clay.Box
import Clay.Color
import Clay.Common
import Clay.Property
import Clay.Stylesheet
import Clay.Size

-- | We implement the generic background property as a type class that accepts
-- multiple value types. This allows us to combine different background aspects
-- into a shorthand syntax.
--
-- In the shorthand a size can only follow a position, separated by a slash,
-- so a 'BackgroundSize' is accepted only paired with a 'BackgroundPosition':
--
-- > background (placed sideCenter sideTop, cover)
--
-- renders @background: center top / cover@.

class Val a => Background a where
  background :: a -> Css
  background = key "background"

instance Background a => Background [a]
instance (Background a, Background b) => Background (a, b)

instance Background Color
instance Background BackgroundPosition
instance {-# OVERLAPPING #-} Background (BackgroundPosition, BackgroundSize)

-- | A position followed by a size, as in the @background@ shorthand.
instance {-# OVERLAPPING #-} Val (BackgroundPosition, BackgroundSize) where
  value (p, s) = value p <> " / " <> value s
instance Background BackgroundRepeat
instance Background BackgroundOrigin
instance Background BackgroundClip
instance Background BackgroundAttachment
instance Background BackgroundImage

-------------------------------------------------------------------------------

backgroundColor :: Color -> Css
backgroundColor = key "background-color"

-------------------------------------------------------------------------------

newtype BackgroundPosition = BackgroundPosition Value
  deriving (Val, Other, Inherit)

placed :: Side -> Side -> BackgroundPosition
placed a b = BackgroundPosition (value (a, b))

positioned :: Size a -> Size a -> BackgroundPosition
positioned a b = BackgroundPosition (value (a, b))

backgroundPosition :: BackgroundPosition -> Css
backgroundPosition = key "background-position"

backgroundPositions :: [BackgroundPosition] -> Css
backgroundPositions = key "background-position"

-------------------------------------------------------------------------------

newtype BackgroundSize = BackgroundSize Value
  deriving (Val, Other, Inherit, Contain)

instance Auto BackgroundSize where auto = auto `by` auto

cover :: BackgroundSize

cover   = BackgroundSize "cover"

by :: Size a -> Size b -> BackgroundSize
by a b = BackgroundSize (value (a, b))

backgroundSize :: BackgroundSize -> Css
backgroundSize = key "background-size"

backgroundSizes :: [BackgroundSize] -> Css
backgroundSizes = key "background-size"

-------------------------------------------------------------------------------

newtype BackgroundRepeat = BackgroundRepeat Value
  deriving (Val, Other, Inherit, None)

repeat, space, round, noRepeat :: BackgroundRepeat

repeat   = BackgroundRepeat "repeat"
space    = BackgroundRepeat "space"
round    = BackgroundRepeat "round"
noRepeat = BackgroundRepeat "no-repeat"

xyRepeat :: BackgroundRepeat -> BackgroundRepeat -> BackgroundRepeat
xyRepeat a b = BackgroundRepeat (value (a, b))

repeatX, repeatY :: BackgroundRepeat

repeatX = xyRepeat repeat noRepeat
repeatY = xyRepeat noRepeat repeat

backgroundRepeat :: BackgroundRepeat -> Css
backgroundRepeat = key "background-repeat"

backgroundRepeats :: [BackgroundRepeat] -> Css
backgroundRepeats = key "background-repeat"

-------------------------------------------------------------------------------

newtype BackgroundImage = BackgroundImage Value
  deriving (Val, Other, Inherit, None)

url :: Text -> BackgroundImage
url u = BackgroundImage ("url(" <> value (literal u) <> ")")

backgroundImage :: BackgroundImage -> Css
backgroundImage = key "background-image"

backgroundImages :: [BackgroundImage] -> Css
backgroundImages = key "background-image" . listOr "none"

-------------------------------------------------------------------------------

newtype BackgroundOrigin = BackgroundOrigin Value
  deriving (Val, Other, Inherit)

origin :: BoxType -> BackgroundOrigin
origin b = BackgroundOrigin (value b)

backgroundOrigin :: BackgroundOrigin -> Css
backgroundOrigin = key "background-origin"

backgroundOrigins :: [BackgroundOrigin] -> Css
backgroundOrigins = key "background-origin"

-------------------------------------------------------------------------------

newtype BackgroundClip = BackgroundClip Value
  deriving (Val, Other, Inherit)

boxClip :: BoxType -> BackgroundClip
boxClip b = BackgroundClip (value b)

backgroundClip :: BackgroundClip -> Css
backgroundClip = key "background-clip"

backgroundClips :: [BackgroundClip] -> Css
backgroundClips = key "background-clip"

-------------------------------------------------------------------------------

newtype BackgroundAttachment = BackgroundAttachment Value
  deriving (Other, Val, Inherit)

attachFixed, attachScroll :: BackgroundAttachment
attachFixed  = BackgroundAttachment "fixed"
attachScroll = BackgroundAttachment "scroll"

backgroundAttachment :: BackgroundAttachment -> Css
backgroundAttachment = key "background-attachment"

backgroundAttachments :: [BackgroundAttachment] -> Css
backgroundAttachments = key "background-attachment"

-------------------------------------------------------------------------------

newtype Side = Side Value
  deriving (Val, Other, Inherit)

-- | We have to prefix these values to avoid conflict with existing property
-- names.

sideTop, sideLeft, sideRight, sideBottom, sideCenter, sideMiddle :: Side

sideTop    = Side "top"
sideLeft   = Side "left"
sideRight  = Side "right"
sideBottom = Side "bottom"
sideCenter = Side "center"
sideMiddle = sideCenter
{-# DEPRECATED sideMiddle "\"middle\" is not a position keyword; use sideCenter" #-}

-------------------------------------------------------------------------------

newtype Direction = Direction Value
  deriving (Val, Other)

-- | The side the gradient runs /toward/, as in the standard syntax's
-- @to bottom@.
--
-- This used to emit a bare side keyword, which is the /legacy/ prefixed
-- syntax and names the side the gradient starts /from/ -- the opposite
-- direction.  A bare keyword is rejected outright by the unprefixed
-- @linear-gradient@, so the standard declaration was dropped by every
-- browser and rendering fell back to whichever vendor-prefixed
-- declaration was still recognized, pointing the wrong way.
--
-- Note that the prefixed declarations Clay emits alongside the standard
-- one share this same text, so they are now the ones that get dropped.
-- That only matters for browsers predating unprefixed gradient support
-- (Chrome 26, Firefox 16, Safari 6.1, IE 10).
straight :: Side -> Direction
straight a = Direction ("to " <> value a)

angular :: Angle a -> Direction
angular a = Direction (value a)

newtype Location = Location Value
  deriving (Val, Other)

class Val a => Loc a where
  location :: a -> Location
  location = Location . value

instance Loc Side
instance Loc (Size a)
instance (Loc a, Loc b) => Loc (a, b)

