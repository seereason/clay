{-# LANGUAGE FlexibleInstances, GeneralizedNewtypeDeriving, OverloadedStrings #-}
module Clay.Flexbox where

import Clay.Common     (Auto, Baseline, Center, End, Inherit, Normal, Other (other), Start)
import Clay.Property
import Clay.Size       (Size)
import Clay.Stylesheet
import Data.String     (fromString)

-- | CSS Flexible Box Layout
-- http://dev.w3.org/csswg/css-flexbox-1

class FlexEnd      a where flexEnd      :: a
class FlexStart    a where flexStart    :: a
class SpaceAround  a where spaceAround  :: a
class SpaceBetween a where spaceBetween :: a
class SpaceEvenly  a where spaceEvenly  :: a
class Stretch      a where stretch      :: a

instance FlexEnd Value      where flexEnd      = "flex-end"
instance FlexStart Value    where flexStart    = "flex-start"
instance SpaceAround Value  where spaceAround  = "space-around"
instance SpaceBetween Value where spaceBetween = "space-between"
instance SpaceEvenly Value  where spaceEvenly  = "space-evenly"
instance Stretch Value      where stretch      = "stretch"

-- | The @stretch@ size keyword (CSS Box Sizing Level 4): the containing
-- block's size minus the box's margin, border and padding.
instance Stretch (Size a)   where stretch      = other "stretch"

-------------------------------------------------------------------------------

newtype AlignContentValue = AlignContentValue Value
  deriving (Val, Other, Inherit, Normal, Start, End, FlexStart, FlexEnd
          , Center, SpaceBetween, SpaceAround, SpaceEvenly, Stretch)

alignContent :: AlignContentValue -> Css
alignContent = key "align-content"

-------------------------------------------------------------------------------

newtype AlignItemsValue = AlignItemValue Value
  deriving (Val, Other, Inherit, Normal, Baseline, Start, End
          , Center, FlexEnd, FlexStart, Stretch)

alignItems :: AlignItemsValue -> Css
alignItems = key "align-items"

-------------------------------------------------------------------------------

newtype AlignSelfValue = AlignSelfValue Value
  deriving (Val, Other, Inherit, Auto, Normal, Baseline, Start, End
          , Center, FlexEnd, FlexStart, Stretch)

alignSelf :: AlignSelfValue -> Css
alignSelf = key "align-self"

-------------------------------------------------------------------------------

-- | The @flex@ shorthand: grow factor, shrink factor and basis.  The
-- factors are non-negative numbers, so @flex 0.5 1 (px 0)@ is allowed.

flex :: Number -> Number -> Size b -> Css
flex g s b = key "flex" (value g ! value s ! value b)

-------------------------------------------------------------------------------

flexBasis :: Size a -> Css
flexBasis = key "flex-basis"

-------------------------------------------------------------------------------

newtype FlexDirection = FlexDirection Value
  deriving (Val, Other)

row, rowReverse, column, columnReverse :: FlexDirection

row           = FlexDirection "row"
rowReverse    = FlexDirection "row-reverse"
column        = FlexDirection "column"
columnReverse = FlexDirection "column-reverse"

flexDirection :: FlexDirection -> Css
flexDirection = key "flex-direction"

-------------------------------------------------------------------------------

flexFlow :: FlexDirection -> FlexWrap -> Css
flexFlow d w = key "flex-flow" (d ! w)

-------------------------------------------------------------------------------

flexGrow :: Number -> Css
flexGrow = key "flex-grow"

flexShrink :: Number -> Css
flexShrink = key "flex-shrink"

-------------------------------------------------------------------------------

newtype FlexWrap = FlexWrap Value
  deriving (Val, Other)

nowrap, wrap, wrapReverse :: FlexWrap

nowrap = FlexWrap "nowrap"
wrap = FlexWrap "wrap"
wrapReverse = FlexWrap "wrap-reverse"

flexWrap :: FlexWrap -> Css
flexWrap = key "flex-wrap"

-------------------------------------------------------------------------------

newtype JustifyContentValue = JustifyContentValue Value
  deriving (Val, Other, Inherit, Normal, Start, End, Center, FlexEnd
          , FlexStart, SpaceAround, SpaceBetween, SpaceEvenly, Stretch)

justifyContent :: JustifyContentValue -> Css
justifyContent = key "justify-content"

-------------------------------------------------------------------------------
-- Box alignment beyond flexbox: justifying items in grid and block
-- layout, and the place-* shorthands.

newtype JustifyItemsValue = JustifyItemsValue Value
  deriving (Val, Other, Inherit, Normal, Baseline, Start, End
          , Center, FlexEnd, FlexStart, Stretch)

justifyItems :: JustifyItemsValue -> Css
justifyItems = key "justify-items"

newtype JustifySelfValue = JustifySelfValue Value
  deriving (Val, Other, Inherit, Auto, Normal, Baseline, Start, End
          , Center, FlexEnd, FlexStart, Stretch)

justifySelf :: JustifySelfValue -> Css
justifySelf = key "justify-self"

-- | @place-content: align justify@.
placeContent :: AlignContentValue -> JustifyContentValue -> Css
placeContent a j = key "place-content" (value a <> " " <> value j)

-- | @place-items: align justify@.
placeItems :: AlignItemsValue -> JustifyItemsValue -> Css
placeItems a j = key "place-items" (value a <> " " <> value j)

-- | @place-self: align justify@.
placeSelf :: AlignSelfValue -> JustifySelfValue -> Css
placeSelf a j = key "place-self" (value a <> " " <> value j)

-------------------------------------------------------------------------------

order :: Int -> Css
order i = key "order" (fromString (show i) :: Value)

-------------------------------------------------------------------------------

-- | The CSS Box Alignment gap properties.  These are not specific to
-- flexbox -- grid and multi-column use them too -- but this is where
-- the rest of the flex alignment lives.  Note that @grid-gap@, in
-- "Clay.Grid", is the older name for the same thing.

gap :: Size a -> Css
gap = key "gap"

columnGap :: Size a -> Css
columnGap = key "column-gap"

rowGap :: Size a -> Css
rowGap = key "row-gap"
