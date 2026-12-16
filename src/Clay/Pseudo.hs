{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE FlexibleInstances #-}
module Clay.Pseudo where

import Data.Text (Text)
import qualified Data.Text as Text

import Clay.Property (Ident (..))
import Clay.Render (renderSelector, renderRefinement)
import Clay.Selector

import qualified Data.Text.Lazy as Lazy

-- List of specific pseudo classes, from:
-- https://developer.mozilla.org/en-US/docs/CSS/Pseudo-classes

-- * Pseudo elements

after, before, firstLetter, firstLine, selection, backdrop, marker, placeholder :: Refinement

after       = "::after"
before      = "::before"
firstLetter = "::first-letter"
firstLine   = "::first-line"
selection   = "::selection"
backdrop    = "::backdrop"
marker      = "::marker"

-- | The @::placeholder@ pseudo-element.  "Clay" exports the
-- @[placeholder]@ attribute under this name, so import this one from
-- "Clay.Pseudo".
placeholder = "::placeholder"

-- | The @::part()@ pseudo-element: the parts of a shadow tree exported
-- with these names.  The names are identifiers, so string literals are
-- escaped: @part [\"label\"]@ renders @::part(label)@.

part :: [Ident] -> Refinement
part ns = func ":part" [Text.intercalate " " (map identSource ns)]

-- * Pseudo classes
link, visited, active, hover, focus, focusVisible, focusWithin, firstChild, lastChild :: Refinement

link       = ":link"
visited    = ":visited"
active     = ":active"
hover      = ":hover"
focus      = ":focus"
focusVisible = ":focus-visible"
focusWithin  = ":focus-within"
firstChild = ":first-child"
lastChild  = ":last-child"

checked, default_, disabled, empty, enabled, firstOfType, indeterminate,
  inRange, invalid, lastOfType, onlyChild, onlyOfType, optional,
  outOfRange, required, root, target, valid :: Refinement

checked       = ":checked"
default_      = ":default"
disabled      = ":disabled"
empty         = ":empty"
enabled       = ":enabled"
firstOfType   = ":first-of-type"
indeterminate = ":indeterminate"
inRange       = ":in-range"
invalid       = ":invalid"
lastOfType    = ":last-of-type"
onlyChild     = ":only-child"
onlyOfType    = ":only-of-type"
optional      = ":optional"
outOfRange    = ":out-of-range"
required      = ":required"
root          = ":root"
target        = ":target"
valid         = ":valid"

lang, nthChild, nthLastChild, nthLastOfType, nthOfType :: Text -> Refinement

lang          n = func "lang"             [n]
nthChild      n = func "nth-child"        [n]
nthLastChild  n = func "nth-last-child"   [n]
nthLastOfType n = func "nth-last-of-type" [n]
nthOfType     n = func "nth-of-type"      [n]

-- | The 'not' pseudo selector can be applied to both a 'Refinement'
--
-- > input # not checked
-- 
-- or a 'Selector'
--
-- > not p
--
-- A combined refinement is negated as a whole: @not (hover <> focus)@
-- renders @:not(:hover:focus)@, matching anything that is not both
-- hovered and focused.  For \"neither\", negate each part:
-- @not hover <> not focus@.

class Not a where
  not :: a -> Refinement

instance Not Selector where
  not r = func "not" [Lazy.toStrict (renderSelector r)]

instance Not Refinement where
  not r = func "not" [Lazy.toStrict (mconcat (renderRefinement r))]

-- * Functional pseudo-classes taking selector lists

-- | @:is()@: matches any of the selectors.  @a # is [\"h1\", \"h2\"]@
-- renders @a:is(h1,h2)@.

is :: [Selector] -> Refinement
is = selectorList "is"

-- | @:where()@: like 'is' but with zero specificity.

where_ :: [Selector] -> Refinement
where_ = selectorList "where"

-- | @:has()@: elements with a descendant matching one of the selectors.
-- Write a relative selector with a leading combinator as a string:
-- @has [\"> img\"]@ renders @:has(> img)@.

has :: [Selector] -> Refinement
has = selectorList "has"

selectorList :: Text -> [Selector] -> Refinement
selectorList f = func f . map (Lazy.toStrict . renderSelector)
