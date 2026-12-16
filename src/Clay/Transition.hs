{-# LANGUAGE
    OverloadedStrings
  , GeneralizedNewtypeDeriving
  #-}
module Clay.Transition
(

-- * The transition propery.

  transition
, transitions

-- * Transition-property.

, transitionProperty
, transitionProperties

-- * Transition-duration.

, transitionDuration
, transitionDurations

-- * Transition-timing-function.

, TimingFunction
, transitionTimingFunction
, transitionTimingFunctions
, ease, easeIn, easeOut, easeInOut, linear, stepStart, stepEnd, stepStop
, stepsStart, stepsStop
, cubicBezier
, StepPosition
, steps
, jumpStart, jumpEnd, jumpNone, jumpBoth, stepPositionStart, stepPositionEnd
, linearPoints

-- * Transition-behavior.

, TransitionBehavior
, transitionBehavior
, allowDiscrete

-- * Transition-delay.
, transitionDelay
, transitionDelays

)
where

import Data.Text (Text)

import Clay.Common
import Clay.Property
import Clay.Stylesheet
import Clay.Time

transition :: Text -> Time -> TimingFunction -> Time -> Css
transition p d f e = key "transition" (p ! d ! f ! e)

transitions :: [(Text, Time, TimingFunction, Time)] -> Css
transitions [] = key "transition" (none :: Value)
transitions x = key "transition"
                $ map (\(p, d, f, e) -> value (p ! d ! f ! e)) x

-------------------------------------------------------------------------------

transitionProperty :: Text -> Css
transitionProperty = key "transition-property"

transitionProperties :: [Text] -> Css
transitionProperties [] = key "transition-property" (none :: Value)
transitionProperties x = key "transition-property" x

-------------------------------------------------------------------------------

transitionDuration :: Time -> Css
transitionDuration = key "transition-duration"

transitionDurations :: [Time] -> Css          
transitionDurations = key "transition-duration" . listOr "0s"

-------------------------------------------------------------------------------

newtype TimingFunction = TimingFunction Value
  deriving (Val, Other, Auto)

ease, easeIn, easeOut, easeInOut, linear, stepStart, stepEnd, stepStop :: TimingFunction

ease       = other "ease"
easeIn     = other "ease-in"
easeOut    = other "ease-out"
easeInOut  = other "ease-in-out"
linear     = other "linear"
stepStart  = other "step-start"
stepEnd    = other "step-end"

stepStop   = stepEnd
{-# DEPRECATED stepStop "Use `stepEnd` instead." #-}

stepsStart, stepsStop :: Integer -> TimingFunction

stepsStart s = other ("steps(" <> value s <> ", start)")
stepsStop  s = other ("steps(" <> value s <> ", end)")

-- | Where the jumps of a 'steps' function fall.
newtype StepPosition = StepPosition Value

jumpStart, jumpEnd, jumpNone, jumpBoth, stepPositionStart, stepPositionEnd :: StepPosition
jumpStart         = StepPosition "jump-start"
jumpEnd           = StepPosition "jump-end"
jumpNone          = StepPosition "jump-none"
jumpBoth          = StepPosition "jump-both"
stepPositionStart = StepPosition "start"
stepPositionEnd   = StepPosition "end"

-- | @steps(n, position)@: @steps 4 jumpNone@ is @steps(4, jump-none)@.
steps :: Integer -> StepPosition -> TimingFunction
steps n (StepPosition p) = other ("steps(" <> value n <> ", " <> p <> ")")

-- | The @linear()@ easing function through output values, each with an
-- optional input percentage: @linearPoints [(0, Nothing), (0.25, Just
-- 75), (1, Nothing)]@ is @linear(0, 0.25 75%, 1)@.
linearPoints :: [(Number, Maybe Number)] -> TimingFunction
linearPoints ps = other ("linear(" <> intercalate ", " (map point ps) <> ")")
  where point (o, i) = value o <> maybe "" (\x -> " " <> value x <> "%") i

-------------------------------------------------------------------------------

-- | Whether properties that can't be interpolated, such as @display@,
-- transition too: 'normal' or 'allowDiscrete'.
newtype TransitionBehavior = TransitionBehavior Value
  deriving (Val, Other, Normal, Inherit, Initial, Unset)

transitionBehavior :: TransitionBehavior -> Css
transitionBehavior = key "transition-behavior"

allowDiscrete :: TransitionBehavior
allowDiscrete = TransitionBehavior "allow-discrete"

-------------------------------------------------------------------------------

cubicBezier :: Number -> Number -> Number -> Number -> TimingFunction
cubicBezier a b c d = other ("cubic-bezier(" <> value [a, b, c, d] <> ")")

transitionTimingFunction :: TimingFunction -> Css
transitionTimingFunction = key "transition-timing-function"

transitionTimingFunctions :: [TimingFunction] -> Css
transitionTimingFunctions = key "transition-timing-function" . listOr "ease"

-------------------------------------------------------------------------------

transitionDelay :: Time -> Css
transitionDelay = key "transition-delay"

transitionDelays :: [Time] -> Css
transitionDelays = key "transition-delay" . listOr "0s"

