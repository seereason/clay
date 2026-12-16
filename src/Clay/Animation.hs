{-# LANGUAGE
    OverloadedStrings
  , GeneralizedNewtypeDeriving
  #-}
module Clay.Animation
(

-- * The animation propery.

  animation
, animations

-- * Animation-delay.

, animationDelay
, animationDelays

-- * Animation-direction.

, AnimationDirection
, animationDirection
, animationDirections
, alternate
, reverse
, alternateReverse

-- * Animation-duration.

, animationDuration
, animationDurations

, IterationCount
, animationIterationCount
, animationIterationCounts
, infinite
, iterationCount

-- * Animation-action-name.

, AnimationName
, animationName
, animationNamed

-- * Animation-play-state.

, PlayState
, animationPlayState
, running
, paused

-- * Animation-fill-mode.

, FillMode
, animationFillMode
, forwards
, backwards

-- * Animation-timing-function.

, animationTimingFunction

)
where

import Data.Monoid
import Data.String (IsString (fromString))
import Prelude hiding (reverse)

import Clay.Common
import Clay.Property
import Clay.Stylesheet
import Clay.Time
import Clay.Transition


animation
  :: AnimationName
  -> Time
  -> TimingFunction
  -> Time
  -> IterationCount
  -> AnimationDirection
  -> FillMode
  -> Css
animation p de f du i di fm = prefixed (browsers <> "animation") (p ! de ! f ! du ! i ! di ! fm)

animations
  :: [ ( AnimationName
       , Time
       , TimingFunction
       , Time
       , IterationCount
       , AnimationDirection
       , FillMode
       )
     ] -> Css
animations = prefixed (browsers <> "animation") . listOr "none"
            . map (\(p, de, f, du, i, di, fm) -> value (p ! de ! f ! du ! i ! di ! fm))

-------------------------------------------------------------------------------

animationDelay :: Time -> Css
animationDelay = prefixed (browsers <> "animation-delay")

animationDelays :: [Time] -> Css
animationDelays = prefixed (browsers <> "animation-delay") . listOr "0s"

-------------------------------------------------------------------------------

newtype AnimationDirection = AnimationDirection Value
  deriving (Val, Other, Normal)

animationDirection :: AnimationDirection -> Css
animationDirection = prefixed (browsers <> "animation-direction")

animationDirections :: [AnimationDirection] -> Css
animationDirections = prefixed (browsers <> "animation-direction") . listOr "normal"

alternate, reverse, alternateReverse :: AnimationDirection
alternate        = AnimationDirection "alternate"
reverse          = AnimationDirection "reverse"
alternateReverse = AnimationDirection "alternate-reverse"

-------------------------------------------------------------------------------

animationDuration :: Time -> Css
animationDuration = prefixed (browsers <> "animation-duration")

animationDurations :: [Time] -> Css
animationDurations = prefixed (browsers <> "animation-duration") . listOr "0s"

-------------------------------------------------------------------------------

newtype IterationCount = IterationCount Value
  deriving (Val, Other, Normal)

animationIterationCount :: IterationCount -> Css
animationIterationCount = prefixed (browsers <> "animation-iteration-count")

animationIterationCounts :: [IterationCount] -> Css
animationIterationCounts = prefixed (browsers <> "animation-iteration-count") . listOr "1"

infinite :: IterationCount
infinite = IterationCount "infinite"

iterationCount :: Number -> IterationCount
iterationCount = IterationCount . value

-------------------------------------------------------------------------------

-- | The name of a @\@keyframes@ rule.  It is an identifier, so a string
-- literal is escaped as with 'ident': @animationName \"x;y\"@ renders
-- @x\\;y@.  Use 'other' for raw CSS.

newtype AnimationName = AnimationName Value
  deriving (Val, Other, Initial, Inherit, Unset, None)

animationNamed :: Ident -> AnimationName
animationNamed = AnimationName . value

instance IsString AnimationName where
  fromString = animationNamed . fromString

animationName :: AnimationName -> Css
animationName = prefixed (browsers <> "animation-name")

-------------------------------------------------------------------------------

newtype PlayState = PlayState Value
  deriving (Val, Other)

animationPlayState :: PlayState -> Css
animationPlayState = prefixed (browsers <> "animation-play-state")

running, paused :: PlayState
running = PlayState "running"
paused  = PlayState "paused"

-------------------------------------------------------------------------------

newtype FillMode = FillMode Value
  deriving (Val, Other, None)

animationFillMode :: FillMode -> Css
animationFillMode = prefixed (browsers <> "animation-fill-mode")

forwards, backwards :: FillMode
forwards  = FillMode "forwards"
backwards = FillMode "backwards"

-------------------------------------------------------------------------------

animationTimingFunction :: TimingFunction -> Css
animationTimingFunction = prefixed (browsers <> "animation-timing-function")

