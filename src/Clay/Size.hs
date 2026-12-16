{-# LANGUAGE
    OverloadedStrings
  , GeneralizedNewtypeDeriving
  , FlexibleInstances
  , ExistentialQuantification
  , StandaloneDeriving
  , TypeFamilies
  , EmptyDataDecls
  #-}
module Clay.Size
(

-- * Size type.
  Size
, LengthUnit
, Percentage
, FlexUnit
, Intrinsic
, Calc
, nil
, unitless

-- * Size constructors.

, cm
, mm
, inches
, px
, pt
, pc
, em
, ex
, ch
, pct
, rem
, lh
, rlh
, vw
, vh
, vmin
, vmax
, vb
, vi
, svw
, svh
, lvw
, lvh
, dvw
, dvh
, svi, svb, svmin, svmax
, lvi, lvb, lvmin, lvmax
, dvi, dvb, dvmin, dvmax
, cqw, cqh, cqi, cqb, cqmin, cqmax
, fr
, trackSize
, maxContent
, minContent
, available
, fitContent

-- * Calculation operators for calc

, (@+@)
, (@-@)
, (@*)
, (*@)
, (@/)
, Rounding
, roundNearest, roundUp, roundDown, roundToZero
, roundSize
, modSize
, remSize
, absSize

-- * Math functions.

, Clay.Size.min
, Clay.Size.max
, clamp

-- * Shorthands for properties that can be applied separately to each box side.

, sym
, sym2
, sym3

-- * Angle type.

, Angle
, Deg
, Rad
, Grad
, Turn

-- * Constructing angles.

, deg
, rad
, grad
, turn

)
where

import Data.Monoid
import Prelude hiding (rem, min, max)
import Data.Text (Text)

import Clay.Common
import Clay.Property
import Clay.Stylesheet

-------------------------------------------------------------------------------

-- | Sizes can be given using a length unit (e.g. em, px).
data LengthUnit

-- | Sizes can be given in percentages.
data Percentage

-- | When combining percentages with units using calc, we get a combination
data Combination

-- | Sizes in @fr@, which only grid track sizes accept.
data FlexUnit

-- | Intrinsic size keywords such as @max-content@.
data Intrinsic

-- | The kinds of size that may appear in @calc()@, @min()@, @max()@ and
-- @clamp()@: lengths, percentages and combinations of them.  @fr@
-- ('FlexUnit') and keywords such as @max-content@ ('Intrinsic') are not
-- allowed there, so they don't type-check as calc operands.
class Calc a
instance Calc LengthUnit
instance Calc Percentage
instance Calc Combination

data Size a =
  SimpleSize Text |
  forall b c. SumSize (Size b) (Size c) |
  forall b c. DiffSize (Size b) (Size c) |
  MultSize Number (Size a) |
  DivSize Number (Size a) |
  forall b c. MinSize (Size b) (Size c) |
  forall b c. MaxSize (Size b) (Size c) |
  forall b c d. ClampSize (Size b) (Size c) (Size d) |
  OtherSize Value

deriving instance Show (Size a)

sizeToText :: Size a -> Text
sizeToText (SimpleSize txt) = txt
sizeToText (SumSize a b) = mconcat ["(", sizeToText a, " + ", sizeToText b, ")"]
sizeToText (DiffSize a b) = mconcat ["(", sizeToText a, " - ", sizeToText b, ")"]
sizeToText (MultSize a b) = mconcat ["(", cssNumberText a, " * ", sizeToText b, ")"]
sizeToText (DivSize a b) = mconcat ["(", sizeToText b, " / ", cssNumberText a, ")"]
sizeToText (MinSize a b) = mconcat ["min(", sizeToText a, ", ", sizeToText b, ")"]
sizeToText (MaxSize a b) = mconcat ["max(", sizeToText a, ", ", sizeToText b, ")"]
sizeToText (ClampSize a b c) =
  mconcat ["clamp(", sizeToText a, ", ", sizeToText b, ", ", sizeToText c, ")"]
sizeToText (OtherSize a) = plain $ unValue a

instance Val (Size a) where
  value (SimpleSize a) = value a
  value (OtherSize a) = a
  -- min(), max() and clamp() are math functions in their own right, so
  -- they are written directly rather than wrapped in calc().  Neither
  -- calc() nor these are vendor prefixed.  Arithmetic nested inside one of them still
  -- renders as a parenthesized expression, which is what a math
  -- function wants -- no inner calc() is required.
  value s@MinSize{} = Value $ Plain (sizeToText s)
  value s@MaxSize{} = Value $ Plain (sizeToText s)
  value s@ClampSize{} = Value $ Plain (sizeToText s)
  value s = Value $ Plain ("calc" <> sizeToText s)

instance Auto (Size a) where auto = OtherSize Clay.Common.autoValue
instance Normal (Size a) where normal = OtherSize Clay.Common.normalValue
instance Inherit (Size a) where inherit = OtherSize Clay.Common.inheritValue
instance None (Size a) where none = OtherSize Clay.Common.noneValue
instance Other (Size a) where other a = OtherSize a

-- | Zero size.
nil :: Size a
nil = SimpleSize "0"

-- | Unitless size (as recommended for line-height).
unitless :: Number -> Size a
unitless i = SimpleSize ((plain . unValue . value) i)

cm, mm, inches, px, pt, pc :: Number -> Size LengthUnit

-- | Size in centimeters.
cm i = SimpleSize (cssNumberText i <> "cm")

-- | Size in millimeters.
mm i = SimpleSize (cssNumberText i <> "mm")

-- | Size in inches (1in = 2.54 cm).
inches i = SimpleSize (cssNumberText i <> "in")

-- | Size in pixels.
px i = SimpleSize (cssNumberText i <> "px")

-- | Size in points (1pt = 1/72 of 1in).
pt i = SimpleSize (cssNumberText i <> "pt")

-- | Size in picas (1pc = 12pt).
pc i = SimpleSize (cssNumberText i <> "pc")

em, ex, ch, rem, lh, rlh, vw, vh, vmin, vmax, vb, vi, svw, svh, lvw, lvh, dvw, dvh :: Number -> Size LengthUnit

-- | Size in em's (computed cssNumberText of the font-size).
em i = SimpleSize (cssNumberText i <> "em")

-- | SimpleSize in ex'es (x-height of the first avaliable font).
ex i = SimpleSize (cssNumberText i <> "ex")

-- | SimpleSize in ch's (The width of the glyph "0" of the element's font).
ch i = SimpleSize (cssNumberText i <> "ch")

-- | SimpleSize in rem's (em's, but always relative to the root element).
rem i = SimpleSize (cssNumberText i <> "rem")

-- | SimpleSize in lh's (Line height of the element).
lh i = SimpleSize (cssNumberText i <> "lh")

-- | SimpleSize in rlh's (lh's, but always relative to the root element).
rlh i = SimpleSize (cssNumberText i <> "rlh")

-- | SimpleSize in vw's (1vw = 1% of viewport width).
vw i = SimpleSize (cssNumberText i <> "vw")

-- | SimpleSize in vh's (1vh = 1% of viewport height).
vh i = SimpleSize (cssNumberText i <> "vh")

-- | SimpleSize in vmin's (the smaller of vw or vh).
vmin i = SimpleSize (cssNumberText i <> "vmin")

-- | SimpleSize in vmax's (the larger of vw or vh).
vmax i = SimpleSize (cssNumberText i <> "vmax")

-- | SimpleSize in vb's (1vb = 1% of the parent's size in the direction of the root element's block axis).
vb i = SimpleSize (cssNumberText i <> "vb")

-- | SimpleSize in vi's (1vi = 1% of the parent's size in the direction of the root element's inline axis).
vi i = SimpleSize (cssNumberText i <> "vi")

-- | SimpleSize in svw's (1svw = 1% of the small viewport's width).
svw i = SimpleSize (cssNumberText i <> "svw")

-- | SimpleSize in svh's (1svh = 1% of the small viewport's height).
svh i = SimpleSize (cssNumberText i <> "svh")

-- | SimpleSize in lvw's (1lvw = 1% of the large viewport's width).
lvw i = SimpleSize (cssNumberText i <> "lvw")

-- | SimpleSize in lvh's (1lvh = 1% of the large viewport's height).
lvh i = SimpleSize (cssNumberText i <> "lvh")

-- | SimpleSize in dvw's (1dvw = 1% of the dynamic viewport's width).
dvw i = SimpleSize (cssNumberText i <> "dvw")

-- | SimpleSize in dvh's (1dvh = 1% of the dynamic viewport's height).
dvh i = SimpleSize (cssNumberText i <> "dvh")

-- | The small (s), large (l) and dynamic (d) viewport's inline size,
-- block size, smaller and larger dimension, 1 unit being 1%.
svi, svb, svmin, svmax, lvi, lvb, lvmin, lvmax, dvi, dvb, dvmin, dvmax :: Number -> Size LengthUnit
svi   = unit "svi"
svb   = unit "svb"
svmin = unit "svmin"
svmax = unit "svmax"
lvi   = unit "lvi"
lvb   = unit "lvb"
lvmin = unit "lvmin"
lvmax = unit "lvmax"
dvi   = unit "dvi"
dvb   = unit "dvb"
dvmin = unit "dvmin"
dvmax = unit "dvmax"

-- | Container query units: 1% of the query container's width, height,
-- inline size, block size, or its smaller or larger dimension.
cqw, cqh, cqi, cqb, cqmin, cqmax :: Number -> Size LengthUnit
cqw   = unit "cqw"
cqh   = unit "cqh"
cqi   = unit "cqi"
cqb   = unit "cqb"
cqmin = unit "cqmin"
cqmax = unit "cqmax"

unit :: Text -> Number -> Size LengthUnit
unit u i = SimpleSize (cssNumberText i <> u)

-- | 'SimpleSize' in fr's (a fractional unit and 1fr is for 1 part of the available space in grid areas).
fr :: Number -> Size FlexUnit
fr i = SimpleSize (cssNumberText i <> "fr")

-- | Use a size as a different kind of size, to put sizes of different
-- kinds in one list of grid tracks: @gridTemplateColumns [fr 1, trackSize
-- (em 10), trackSize maxContent]@.  It bypasses the unit check, so don't use
-- the result in a calc expression.
trackSize :: Size a -> Size b
trackSize (SimpleSize t)    = SimpleSize t
trackSize (SumSize a b)     = SumSize a b
trackSize (DiffSize a b)    = DiffSize a b
trackSize (MultSize n a)    = MultSize n (trackSize a)
trackSize (DivSize n a)     = DivSize n (trackSize a)
trackSize (MinSize a b)     = MinSize a b
trackSize (MaxSize a b)     = MaxSize a b
trackSize (ClampSize a b c) = ClampSize a b c
trackSize (OtherSize v)     = OtherSize v

-- | SimpleSize for the intrinsic preferred width.
maxContent :: Size Intrinsic
maxContent = SimpleSize "max-content"

-- | SimpleSize for the intrinsic minimum width.
minContent :: Size Intrinsic
minContent = SimpleSize "min-content"

-- | Not a CSS keyword; renders the standard @stretch@ (the containing
-- block's size minus the box's margin, border and padding), which is
-- 'Clay.Flexbox.stretch' at type 'Size'.
available :: Size Intrinsic
available = SimpleSize "stretch"
{-# DEPRECATED available "\"available\" is not a CSS keyword; use stretch" #-}

-- | The larger of the intrinsic minimum width or the smaller of the intrinsic preferred width and the available width.
fitContent :: Size Intrinsic
fitContent = SimpleSize "fit-content"

-- | SimpleSize in percents.
pct :: Number -> Size Percentage
pct i = SimpleSize (cssNumberText i <> "%")

instance Num (Size LengthUnit) where
  fromInteger = px . fromInteger
  (+)    = error   "plus not implemented for Size"
  (*)    = error  "times not implemented for Size"
  abs    = error    "abs not implemented for Size"
  signum = error "signum not implemented for Size"
  negate = error "negate not implemented for Size"

instance Fractional (Size LengthUnit) where
  fromRational = px . fromRational
  recip  = error  "recip not implemented for Size"

instance Num (Size Percentage) where
  fromInteger = pct . fromInteger
  (+)    = error   "plus not implemented for Size"
  (*)    = error  "times not implemented for Size"
  abs    = error    "abs not implemented for Size"
  signum = error "signum not implemented for Size"
  negate = error "negate not implemented for Size"

instance Fractional (Size Percentage) where
  fromRational = pct . fromRational
  recip  = error  "recip not implemented for Size"

-- | Type family to define what is the result of a calc operation

type family SizeCombination sa sb where
  SizeCombination Percentage Percentage = Percentage
  SizeCombination LengthUnit LengthUnit = LengthUnit
  SizeCombination a b = Combination

-- | Plus operator to combine sizes into calc function
infixl 6 @+@
(@+@) :: (Calc a, Calc b) => Size a -> Size b -> Size (SizeCombination a b)
a @+@ b = SumSize a b

-- | Minus operator to combine sizes into calc function
infixl 6 @-@
(@-@) :: (Calc a, Calc b) => Size a -> Size b -> Size (SizeCombination a b)
a @-@ b = DiffSize a b

-- | Times operator to combine sizes into calc function
infixl 7 *@
(*@) :: Calc a => Number -> Size a -> Size a
a *@ b = MultSize a b

-- | Reversed times operator to combine sizes into calc function
infixl 7 @*
(@*) :: Calc a => Size a -> Number -> Size a
a @* b = MultSize b a

-- | Division operator to combine sizes into calc function
infixl 7 @/
(@/) :: Calc a => Size a -> Number -> Size a
a @/ b = DivSize b a

-- | The smaller of two sizes, as the CSS @min()@ function.  Like the
-- calc operators above, the two need not share a unit:
--
-- > width (Clay.Size.min (pct 100) (em 40))   -- min(100%, 40em)
--
-- These shadow 'Prelude.min' and 'Prelude.max', so they are not
-- re-exported by "Clay" -- import "Clay.Size" for them, the same way
-- "Clay.Filter"'s @url@ and @opacity@ are reached.
min :: (Calc a, Calc b) => Size a -> Size b -> Size (SizeCombination a b)
min a b = MinSize a b

-- | The larger of two sizes, as the CSS @max()@ function.
max :: (Calc a, Calc b) => Size a -> Size b -> Size (SizeCombination a b)
max a b = MaxSize a b

-- | A size held between a floor and a ceiling, as the CSS @clamp()@
-- function.  The arguments are the minimum, the preferred value and
-- the maximum, in that order:
--
-- > fontSize (clamp (em 1) (vw 2.5) (em 2))   -- clamp(1em, 2.5vw, 2em)
--
-- Unlike 'min' and 'max' this one clashes with nothing in the Prelude,
-- so "Clay" re-exports it.
clamp :: (Calc a, Calc b, Calc c) => Size a -> Size b -> Size c -> Size (SizeCombination a (SizeCombination b c))
clamp a b c = ClampSize a b c

-------------------------------------------------------------------------------

sym :: (a -> a -> a -> a -> Css) -> a -> Css
sym k a = k a a a a

sym3 :: (tb -> l -> tb -> r -> Css) -> tb -> l -> r -> Css
sym3 k tb l r = k tb l tb r

sym2 :: (tb -> lr -> tb -> lr -> Css) -> tb -> lr -> Css
sym2 k tb lr = k tb lr tb lr

-------------------------------------------------------------------------------

data Deg
data Rad
data Grad
data Turn

newtype Angle a = Angle Value
  deriving (Val, Auto, Inherit, Other)

-- | Angle in degrees.
deg :: Number -> Angle Deg
deg i = Angle (value i <> "deg")

-- | Angle in radians.
rad :: Number -> Angle Rad
rad i = Angle (value i <> "rad")

-- | Angle in gradians (also knows as gons or grades).
grad :: Number -> Angle Grad
grad i = Angle (value i <> "grad")

-- | Angle in turns.
turn :: Number -> Angle Turn
turn i = Angle (value i <> "turn")

instance Num (Angle Deg) where
  fromInteger = deg . fromInteger
  (+)    = error   "plus not implemented for Angle"
  (*)    = error  "times not implemented for Angle"
  abs    = error    "abs not implemented for Angle"
  signum = error "signum not implemented for Angle"
  negate = error "negate not implemented for Angle"

instance Fractional (Angle Deg) where
  fromRational = deg . fromRational
  recip  = error  "recip not implemented for Angle"

instance Num (Angle Rad) where
  fromInteger = rad . fromInteger
  (+)    = error   "plus not implemented for Angle"
  (*)    = error  "times not implemented for Angle"
  abs    = error    "abs not implemented for Angle"
  signum = error "signum not implemented for Angle"
  negate = error "negate not implemented for Angle"

instance Fractional (Angle Rad) where
  fromRational = rad . fromRational
  recip  = error  "recip not implemented for Angle"

instance Num (Angle Grad) where
  fromInteger = grad . fromInteger
  (+)    = error   "plus not implemented for Angle"
  (*)    = error  "times not implemented for Angle"
  abs    = error    "abs not implemented for Angle"
  signum = error "signum not implemented for Angle"
  negate = error "negate not implemented for Angle"

instance Fractional (Angle Grad) where
  fromRational = grad . fromRational
  recip  = error  "recip not implemented for Angle"

instance Num (Angle Turn) where
  fromInteger = turn . fromInteger
  (+)    = error   "plus not implemented for Angle"
  (*)    = error  "times not implemented for Angle"
  abs    = error    "abs not implemented for Angle"
  signum = error "signum not implemented for Angle"
  negate = error "negate not implemented for Angle"

instance Fractional (Angle Turn) where
  fromRational = turn . fromRational
  recip  = error  "recip not implemented for Angle"

-------------------------------------------------------------------------------
-- Stepped value functions (CSS Values 4).  Like 'min' and 'max' they are
-- math functions in their own right, not wrapped in calc().

-- | How 'roundSize' rounds.
newtype Rounding = Rounding Text

roundNearest, roundUp, roundDown, roundToZero :: Rounding
roundNearest = Rounding "nearest"
roundUp      = Rounding "up"
roundDown    = Rounding "down"
roundToZero  = Rounding "to-zero"

-- | Round a size to a multiple of a step: @roundSize roundDown (vw 33)
-- (px 10)@ renders @round(down, 33vw, 10px)@.
roundSize :: (Calc a, Calc b) => Rounding -> Size a -> Size b -> Size (SizeCombination a b)
roundSize (Rounding r) a b = OtherSize (Value (Plain ("round(" <> r <> ", " <> sizeToText a <> ", " <> sizeToText b <> ")")))

-- | The remainder of the first size divided by the second, with the sign
-- of the divisor (@mod()@) or of the dividend (@rem()@; 'rem' is the
-- unit).
modSize, remSize :: (Calc a, Calc b) => Size a -> Size b -> Size (SizeCombination a b)
modSize a b = OtherSize (Value (Plain ("mod(" <> sizeToText a <> ", " <> sizeToText b <> ")")))
remSize a b = OtherSize (Value (Plain ("rem(" <> sizeToText a <> ", " <> sizeToText b <> ")")))

-- | The absolute value of a size.
absSize :: Calc a => Size a -> Size a
absSize a = OtherSize (Value (Plain ("abs(" <> sizeToText a <> ")")))
