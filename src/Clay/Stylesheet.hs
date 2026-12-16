{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}
module Clay.Stylesheet where

import Control.Applicative
import Control.Arrow (second)
import Control.Monad.Writer (Writer, execWriter, tell)
import Data.Maybe (isJust)
import Data.String (IsString)
import Data.Text (Text)

import Clay.Selector hiding (Child)
import Clay.Property
import Clay.Common

-------------------------------------------------------------------------------

newtype MediaType = MediaType Value
  deriving (Val, Other, Show, All)

data NotOrOnly = Not | Only
  deriving Show

data MediaQuery = MediaQuery (Maybe NotOrOnly) MediaType [Feature]
  deriving Show

data Feature
  = Feature Text (Maybe Value)
    -- ^ @(name)@ or @(name: value)@.
  | FeatureRange Value
    -- ^ A range in Media Queries 4 syntax, such as @width >= 600px@,
    -- rendered in parentheses.
  | FeatureOr [Feature]
    -- ^ Features any of which may hold: @((a) or (b))@.
  deriving Show

newtype CommentText = CommentText { unCommentText :: Text }
  deriving (Show, IsString, Semigroup, Monoid)

data Modifier
  = Important
  | Comment CommentText
  deriving (Show)

_Important :: Modifier -> Maybe Text
_Important Important   = Just "!important"
_Important (Comment _) = Nothing

_Comment :: Modifier -> Maybe CommentText
_Comment (Comment c) = Just c
_Comment Important   = Nothing

-------------------------------------------------------------------------------

data App
  = Self   Refinement
  | Root   Selector
  | Pop    Int
  | Child  Selector
  | Sub    Selector
  deriving Show

data Keyframes = Keyframes Text [(Number, [Rule])]
  deriving Show

data Rule
  = Property [Modifier] (Key ()) Value
  | Nested   App [Rule]
  | Query    MediaQuery [Rule]
  | Face     [Rule]
  | Keyframe Keyframes
  | Import   Text
  | Group    GroupHead [Rule]
    -- ^ A conditional or grouping at-rule whose body holds style rules,
    -- such as @\@supports@ or @\@layer@.
  | Layers   [Text]
    -- ^ The statement form of @\@layer@, declaring layer order.
  | PropertyRule Text [Rule]
    -- ^ @\@property@ with its descriptors.
  deriving Show

-- | The prelude of a grouping at-rule.

data GroupHead
  = LayerHead     (Maybe Text)
  | SupportsHead  Supports
  | ContainerHead (Maybe Text) [Feature]
  | ScopeHead     (Maybe Selector) (Maybe Selector)
  | StartingStyleHead
  deriving Show

-- | A feature query for 'supports'.

data Supports
  = SupportsDeclaration [Rule]
    -- ^ The properties of a 'Css' value, each tested as @(name: value)@.
  | SupportsSelector Selector
  | SupportsNot Supports
  | SupportsAnd [Supports]
  | SupportsOr [Supports]
  deriving Show

newtype StyleM a = S (Writer [Rule] a)
  deriving (Functor, Applicative, Monad)

runS :: Css -> [Rule]
runS (S a) = execWriter a

rule :: Rule -> Css
rule a = S (tell [a])

-- | The `Css` context is used to collect style rules which are mappings from
-- selectors to style properties. The `Css` type is a computation in the
-- `StyleM` monad that just collects and doesn't return anything.

type Css = StyleM ()

instance Semigroup Css where
  (<>) = liftA2 (<>)

instance Monoid Css where
  mempty = pure ()
  mappend = (<>)

-- | Add a new style property to the stylesheet with the specified `Key` and
-- value. The value can be any type that is in the `Val' typeclass, with other
-- words: can be converted to a `Value`.

key :: Val a => Key a -> a -> Css
key k v = rule $ Property [] (cast k) (value v)

-- | Add a new style property to the stylesheet with the specified `Key` and
-- value, like `key` but use a `Prefixed` key.

prefixed :: Val a => Prefixed -> a -> Css
prefixed xs = key (Key xs)

-- | Set a custom property (a CSS variable): @customProperty \"gap\" (px 4)@
-- renders @--gap: 4px@.  The name is an identifier, escaped as needed,
-- without the leading @--@.

customProperty :: Val a => Ident -> a -> Css
customProperty n = key (Key (Plain ("--" <> identSource n)))

-- | Refer to a custom property, as @var(--name)@, anywhere a value of a
-- type with an 'Other' instance is expected: @width (var_ \"gap\")@.
-- The underscore avoids the @var@ element.

var_ :: Other a => Ident -> a
var_ n = other (Value (Plain ("var(--" <> identSource n <> ")")))

-- | 'var_' with a fallback used when the property is not set:
-- @varOr \"gap\" (px 4)@ renders @var(--gap, 4px)@.

varOr :: (Other a, Val b) => Ident -> b -> a
varOr n d = other (Value (Plain ("var(--" <> identSource n <> ", ") <> unValue (value d) <> Plain ")"))

infix 4 -:

-- | The colon operator can be used to add style rules to the current context
-- for which there is no embedded version available. Both the key and the value
-- are plain text values and rendered as is to the output CSS.

(-:) :: Key Text -> Text -> Css
(-:) = key

-------------------------------------------------------------------------------

infixr 5 <?
infixr 5 ?
infixr 5 &

-- | Assign a stylesheet to a selector. When the selector is nested inside an
-- outer scope it will be composed with `deep`.

(?) :: Selector -> Css -> Css
(?) sel rs = rule $ Nested (Sub sel) (runS rs)

-- | Assign a stylesheet to a selector. When the selector is nested inside an
-- outer scope it will be composed with `|>`.

(<?) :: Selector -> Css -> Css
(<?) sel rs = rule $ Nested (Child sel) (runS rs)

-- | Assign a stylesheet to a filter selector. When the selector is nested
-- inside an outer scope it will be composed with the `with` selector.

(&) :: Refinement -> Css -> Css
(&) p rs = rule $ Nested (Self p) (runS rs)

-- | Root is used to add style rules to the top scope.

root :: Selector -> Css -> Css
root sel rs = rule $ Nested (Root sel) (runS rs)

-- | Pop is used to add style rules to selectors defined in an outer scope. The
-- counter specifies how far up the scope stack we want to add the rules.

pop :: Int -> Css -> Css
pop i rs = rule $ Nested (Pop i) (runS rs)

-------------------------------------------------------------------------------

-- | Apply a set of style rules when the media type and feature queries apply.

query :: MediaType -> [Feature] -> Css -> Css
query ty fs rs = rule $ Query (MediaQuery Nothing ty fs) (runS rs)

-- | Apply a set of style rules when the feature queries apply, without a
-- media type: @\@media (hover: hover) and (width >= 600px)@.

queryFeatures :: [Feature] -> Css -> Css
queryFeatures fs rs = rule $ Query (MediaQuery Nothing (MediaType "") fs) (runS rs)

-- | Apply a set of style rules when the media type and feature queries do not apply.

queryNot :: MediaType -> [Feature] -> Css -> Css
queryNot ty fs rs = rule $ Query (MediaQuery (Just Not) ty fs) (runS rs)

-- | Apply a set of style rules only when the media type and feature queries apply.

queryOnly :: MediaType -> [Feature] -> Css -> Css
queryOnly ty fs rs = rule $ Query (MediaQuery (Just Only) ty fs) (runS rs)

-------------------------------------------------------------------------------

-- | Define an animation's keyframes.  The name is an identifier, escaped
-- like a class name, so a string literal is used as data.

keyframes :: Ident -> [(Number, Css)] -> Css
keyframes n xs = rule $ Keyframe (Keyframes (identSource n) (map (second runS) xs))

keyframesFromTo :: Ident -> Css -> Css -> Css
keyframesFromTo n a b = keyframes n [(0, a), (100, b)]

-------------------------------------------------------------------------------

-- | Define a new font-face.

fontFace :: Css -> Css
fontFace rs = rule $ Face (runS rs)


-- | Import a CSS file from a URL.  The URL is data, quoted when rendered.
-- Imports are always rendered first, wherever they are written, because
-- CSS ignores an @\@import@ that follows any other rule.

importUrl :: Text -> Css
importUrl l = rule $ Import l

-------------------------------------------------------------------------------

-- | Put style rules in a cascade layer: @layer \"base\" (p ? color red)@
-- renders @\@layer base{p{color:red}}@.

layer :: Ident -> Css -> Css
layer n rs = rule $ Group (LayerHead (Just (identSource n))) (runS rs)

-- | Put style rules in an anonymous cascade layer.

anonymousLayer :: Css -> Css
anonymousLayer rs = rule $ Group (LayerHead Nothing) (runS rs)

-- | Declare the order of cascade layers: @layers [\"reset\", \"base\"]@
-- renders @\@layer reset, base;@.

layers :: [Ident] -> Css
layers ns = rule $ Layers (map identSource ns)

-- | Apply style rules when the browser supports a feature:
-- @supports (supportsDeclaration (display grid)) (...)@ renders
-- @\@supports (display: grid){...}@.

supports :: Supports -> Css -> Css
supports c rs = rule $ Group (SupportsHead c) (runS rs)

-- | Test whether the browser supports these declarations; several are
-- all required.

supportsDeclaration :: Css -> Supports
supportsDeclaration = SupportsDeclaration . runS

-- | Test whether the browser supports a selector: @selector(:has(a))@.

supportsSelector :: Selector -> Supports
supportsSelector = SupportsSelector

supportsNot :: Supports -> Supports
supportsNot = SupportsNot

supportsAnd, supportsOr :: [Supports] -> Supports
supportsAnd = SupportsAnd
supportsOr  = SupportsOr

-- | Apply style rules when the nearest size container matches the
-- features, as in "Clay.Media": @container Nothing [Media.atLeast
-- \"width\" (px 400)] (...)@ renders @\@container (width >= 400px){...}@.
-- Name the container to query a particular one.

container :: Maybe Ident -> [Feature] -> Css -> Css
container n fs rs = rule $ Group (ContainerHead (identSource <$> n) fs) (runS rs)

-- | Limit style rules to a subtree: @atScope (Just \".card\") (Just
-- \".content\") (...)@ renders @\@scope (.card) to (.content){...}@.
-- (\"scope\" is an HTML attribute in "Clay".)

atScope :: Maybe Selector -> Maybe Selector -> Css -> Css
atScope a b rs = rule $ Group (ScopeHead a b) (runS rs)

-- | Styles an element starts from on its first style update, so that
-- it can transition in: @\@starting-style{...}@.

startingStyle :: Css -> Css
startingStyle rs = rule $ Group StartingStyleHead (runS rs)

-- | Register a custom property: its syntax (such as @\"\<length\>\"@),
-- whether it inherits, and its initial value, which is required unless
-- the syntax is @\"*\"@.

registerProperty :: Val a => Ident -> Text -> Bool -> Maybe a -> Css
registerProperty n syn inh ini = rule $ PropertyRule ("--" <> identSource n) $ runS $ do
  key "syntax" (literal syn)
  key "inherits" (if inh then "true" else "false" :: Value)
  maybe (pure ()) (key "initial-value") ini

-- | Indicate the supplied css should override css declarations that would
-- otherwise take precedence.
--
-- Use sparingly.
important :: Css -> Css
important = foldMap (rule . addImportant) . runS

-- The last case indicates there may be something wrong in the typing, as
-- it shouldn't be possible to make a non-property important. In practice,
-- this implementation means only the directly applied property rule is
-- affected, i.e. no nested rules. That could be changed by adding recursive cases.
addImportant :: Rule -> Rule
addImportant (Property ms@(filter (isJust . _Important) -> (_:_)) k v) =
  Property ms k v
addImportant (Property ms k v  ) = Property (Important : ms) k v
addImportant r                   = r
