{-# LANGUAGE
    OverloadedStrings
  , FlexibleInstances
  , GeneralizedNewtypeDeriving
  #-}
module Clay.Gradient
(
-- * Color ramp type.

  Ramp
, ToRamp (ramp)
, ColorStop
, stop, stopAt, stopBetween, hint

-- * Linear gradients.

, linearGradient
, hGradient
, vGradient

-- * Radial gradients.

, Radial
, circle, ellipse
, circular, elliptical

, Extend
, closestSide, closestCorner, farthestSide, farthestCorner

, radialGradient

-- * Repeating gradients.

, repeatingLinearGradient
, hRepeatingGradient
, vRepeatingGradient
, repeatingRadialGradient

-- * Conic gradients.

, conicGradient
, repeatingConicGradient

)
where

import Clay.Color
import Clay.Common
import Clay.Property
import Clay.Size
import Clay.Background

-- | Colour stops at percentages, the original form of a ramp.
type Ramp = [(Color, Size Percentage)]

-- | Anything a gradient's colour stops can be given as: a 'Ramp', or a
-- list of 'ColorStop's.
class ToRamp r where
  ramp :: r -> Value

instance ToRamp [(Color, Size Percentage)] where
  ramp xs = value (map (\(a, b) -> value (value a, value b)) xs)

instance ToRamp [ColorStop] where
  ramp = value . map stopValue

-- | A colour stop in the full CSS syntax: positions may be omitted,
-- doubled, or any length or angle, and a colour hint may sit between two
-- stops.
data ColorStop
  = ColorStop Color [Value]
  | ColorHint Value

stopValue :: ColorStop -> Value
stopValue (ColorStop c ps) = mconcat (value c : map (" " <>) ps)
stopValue (ColorHint p)    = p

-- | A stop with no position; the browser spaces such stops evenly.
stop :: Color -> ColorStop
stop c = ColorStop c []

-- | A stop at a position, a length or percentage (or an angle, in a conic
-- gradient).
stopAt :: Val p => Color -> p -> ColorStop
stopAt c p = ColorStop c [value p]

-- | A stop that holds its colour from one position to another.
stopBetween :: (Val p, Val q) => Color -> p -> q -> ColorStop
stopBetween c p q = ColorStop c [value p, value q]

-- | A colour hint: where the colours either side of it are mixed half and
-- half.
hint :: Val p => p -> ColorStop
hint = ColorHint . value

-------------------------------------------------------------------------------

linearGradient :: ToRamp r => Direction -> r -> BackgroundImage
linearGradient d xs = other $
  "linear-gradient(" <> value d <> "," <> ramp xs <> ")"

hGradient, vGradient :: Color -> Color -> BackgroundImage

-- The sides are the ones the gradient runs toward, so that the first
-- color is at the left/top as before.  They read as the opposite of
-- what they were because 'straight' used to take the side the gradient
-- started from.
hGradient = shortcut (linearGradient (straight sideRight ))
vGradient = shortcut (linearGradient (straight sideBottom))

-------------------------------------------------------------------------------

repeatingLinearGradient :: ToRamp r => Direction -> r -> BackgroundImage
repeatingLinearGradient d xs = other $
  "repeating-linear-gradient(" <> value d <> "," <> ramp xs <> ")"

hRepeatingGradient, vRepeatingGradient :: Color -> Color -> BackgroundImage

hRepeatingGradient = shortcut (repeatingLinearGradient (straight sideRight ))
vRepeatingGradient = shortcut (repeatingLinearGradient (straight sideBottom))

-------------------------------------------------------------------------------

newtype Radial = Radial Value
  deriving (Val, Other)

circle :: Extend -> Radial
circle ext = Radial ("circle " <> value ext)

ellipse :: Extend -> Radial
ellipse ext = Radial ("ellipse " <> value ext)

circular :: Size LengthUnit -> Radial
circular radius = Radial (value (radius, radius))

elliptical :: Size a -> Size a -> Radial
elliptical radx rady = Radial (value (radx, rady))

newtype Extend = Extend Value
  deriving (Val, Other)

closestSide, closestCorner, farthestSide, farthestCorner :: Extend

closestSide    = Extend "closest-side"
closestCorner  = Extend "closest-corner"
farthestSide   = Extend "farthest-side"
farthestCorner = Extend "farthest-corner"

-------------------------------------------------------------------------------

-- | A radial gradient centred at the given position, in the standard
-- syntax: @radialGradient sideCenter (circle closestSide) ramp@ renders
-- @radial-gradient(circle closest-side at center,...)@.
radialGradient :: (Loc l, ToRamp r) => l -> Radial -> r -> BackgroundImage
radialGradient d r xs = other $
  "radial-gradient(" <> value r <> " at " <> value d <> "," <> ramp xs <> ")"

repeatingRadialGradient :: (Loc l, ToRamp r) => l -> Radial -> r -> BackgroundImage
repeatingRadialGradient d r xs = other $
  "repeating-radial-gradient(" <> value r <> " at " <> value d <> "," <> ramp xs <> ")"

-------------------------------------------------------------------------------

shortcut :: (Ramp -> BackgroundImage) -> Color -> Color -> BackgroundImage
shortcut g f t = g [(f, (pct 0)), (t, (pct 100))]


-------------------------------------------------------------------------------

-- | A conic gradient, its colours swept round a centre: the starting
-- angle (if not straight up) and the centre, @conicGradient (Just (deg
-- 45)) sideCenter [stopAt red (deg 0), stopAt blue (deg 90)]@ renders
-- @conic-gradient(from 45deg at center,#ff0000 0deg,#0000ff 90deg)@.
conicGradient :: (Loc l, ToRamp r) => Maybe (Angle a) -> l -> r -> BackgroundImage
conicGradient a l xs = other $
  "conic-gradient(" <> conicHead a l <> "," <> ramp xs <> ")"

repeatingConicGradient :: (Loc l, ToRamp r) => Maybe (Angle a) -> l -> r -> BackgroundImage
repeatingConicGradient a l xs = other $
  "repeating-conic-gradient(" <> conicHead a l <> "," <> ramp xs <> ")"

conicHead :: Loc l => Maybe (Angle a) -> l -> Value
conicHead a l = maybe "" (\x -> "from " <> value x <> " ") a <> "at " <> value l
