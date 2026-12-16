{-# LANGUAGE OverloadedStrings #-}
module Clay.Render
( Config (..)
, pretty
, compact
, render
, htmlInline
, putCss
, renderWith
, renderSelector
, renderRefinement
, withBanner
)
where

import           Control.Applicative
import           Control.Monad.Writer
import           Data.List              (sort)
import           Data.Maybe
import           Data.Text              (Text)
import           Data.Text.Lazy.Builder
import           Prelude                hiding ((**))

import qualified Data.Text              as Text
import qualified Data.Text.Lazy         as Lazy
import qualified Data.Text.Lazy.IO      as Lazy

import           Clay.Property
import           Clay.Selector
import           Clay.Stylesheet        hiding (Child, query, rule)

import qualified Clay.Stylesheet        as Rule


data Config = Config
  { indentation    :: Builder
  , newline        :: Builder
  , sep            :: Builder
  , lbrace         :: Builder
  , rbrace         :: Builder
  , finalSemicolon :: Bool
  , warn           :: Bool
  , align          :: Bool
  , banner         :: Bool
  , comments       :: Bool
  }

-- | Configuration to print to a pretty human readable CSS output.

pretty :: Config
pretty = Config
  { indentation    = "  "
  , newline        = "\n"
  , sep            = " "
  , lbrace         = "{"
  , rbrace         = "}"
  , finalSemicolon = True
  , warn           = True
  , align          = True
  , banner         = True
  , comments       = True
  }

-- | Configuration to print to a compacted unreadable CSS output.

compact :: Config
compact = Config
  { indentation    = ""
  , newline        = ""
  , sep            = ""
  , lbrace         = "{"
  , rbrace         = "}"
  , finalSemicolon = False
  , warn           = False
  , align          = False
  , banner         = False
  , comments       = False
  }

-- | Configuration to print to a compacted unreadable CSS output for embedding inline with HTML.

htmlInline :: Config
htmlInline = Config
  { indentation    = ""
  , newline        = ""
  , sep            = ""
  , lbrace         = ""
  , rbrace         = ""
  , finalSemicolon = False
  , warn           = False
  , align          = False
  , banner         = False
  , comments       = False
  }

-- | Render to CSS using the default configuration (`pretty`) and directly
-- print to the standard output.

putCss :: Css -> IO ()
putCss = Lazy.putStr . render

-- | Render a stylesheet with the default configuration. The pretty printer is
-- used by default.

render :: Css -> Lazy.Text
render = renderWith pretty []

-- | Render a stylesheet with a custom configuration and an optional outer
-- scope.

renderWith :: Config -> [App] -> Css -> Lazy.Text
renderWith cfg top css
  = renderBanner cfg
  . toLazyText
  $ imp cfg `foldMap` is <> rules cfg top rs
  where (is, rs) = hoistImports (runS css)

-- | Take every @\@import@ out of the rule tree, in source order.  CSS
-- only honours them at the top of a stylesheet, before any other rule,
-- so one written inside a nested rule or query is moved there.

hoistImports :: [Rule] -> ([Text], [Rule])
hoistImports = foldMap one
  where
    one (Import i)     = ([i], [])
    one (Nested a ns)  = (: []) . Nested a <$> hoistImports ns
    one (Query q ns)   = (: []) . Query q <$> hoistImports ns
    one (Face ns)      = (: []) . Face <$> hoistImports ns
    one (Keyframe (Keyframes n fs)) =
      let hs = map (\(p, ns) -> (p, hoistImports ns)) fs
       in (foldMap (fst . snd) hs, [Keyframe (Keyframes n [(p, snd h) | (p, h) <- hs])])
    one (Group h ns)   = (: []) . Group h <$> hoistImports ns
    one (PropertyRule n ns) = (: []) . PropertyRule n <$> hoistImports ns
    one r@(Layers _)   = ([], [r])
    one r@(Property {}) = ([], [r])

-- | Render a single CSS `Selector`.

renderSelector :: Selector -> Lazy.Text
renderSelector = toLazyText . selector compact

-- | Render a CSS `Refinement`.
renderRefinement :: Refinement -> [Lazy.Text]
renderRefinement r = toLazyText . predicate <$> unFilter r

-------------------------------------------------------------------------------

renderBanner :: Config -> Lazy.Text -> Lazy.Text
renderBanner cfg
  | banner cfg = withBanner
  | otherwise  = id

withBanner :: Lazy.Text -> Lazy.Text
withBanner = (<> "\n/* Generated with Clay, http://fvisser.nl/clay */")

kframe :: Config -> Keyframes -> Builder
kframe cfg (Keyframes name xs) =
  mconcat [ "@keyframes "
          , fromText name
          , newline cfg
          , lbrace cfg
          , newline cfg
          , foldMap (frame cfg) xs
          , rbrace cfg
          , newline cfg
          , newline cfg
          ]

frame :: Config -> (Number, [Rule]) -> Builder
frame cfg (p, rs) =
  mconcat
    [ fromText (cssNumberText p)
    , "% "
    , rules cfg [] rs
    ]

query :: Config -> MediaQuery -> [App] -> [Rule] -> Builder
query cfg q sel rs =
  mconcat
    [ mediaQuery q
    , newline cfg
    , lbrace cfg
    , newline cfg
    , rules cfg sel rs
    , rbrace cfg
    , newline cfg
    ]

mediaQuery :: MediaQuery -> Builder
mediaQuery (MediaQuery no ty fs) = mconcat
  [ "@media "
  , case no of
      Nothing   -> ""
      Just Not  -> "not "
      Just Only -> "only "
  , if typeless
      then intercalate " and " (feature <$> fs)
      else mediaType ty <> mconcat ((" and " <>) . feature <$> fs)
  ]
  where typeless = case ty of MediaType (Value v) -> plain v == ""

mediaType :: MediaType -> Builder
mediaType (MediaType (Value v)) = fromText (plain v)

feature :: Feature -> Builder
feature (Feature k mv) =
  case mv of
    Nothing        -> mconcat [ "(", fromText k, ")" ]
    Just (Value v) -> mconcat
      [ "(" , fromText k , ": " , fromText (plain v) , ")" ]
feature (FeatureRange (Value v)) = mconcat [ "(", fromText (plain v), ")" ]
feature (FeatureOr fs) = mconcat [ "(", intercalate " or " (feature <$> fs), ")" ]

-- | A grouping at-rule.  Like a media query, its body is rendered in the
-- enclosing selector's scope.

group :: Config -> GroupHead -> [App] -> [Rule] -> Builder
group cfg h sel rs =
  mconcat
    [ groupHead h
    , newline cfg
    , lbrace cfg
    , newline cfg
    , rules cfg sel rs
    , rbrace cfg
    , newline cfg
    ]

groupHead :: GroupHead -> Builder
groupHead (LayerHead n) = "@layer" <> maybe "" ((" " <>) . fromText) n
groupHead (SupportsHead c) = "@supports " <> supportsCondition c
groupHead (ContainerHead n fs) = mconcat
  [ "@container"
  , maybe "" ((" " <>) . fromText) n
  , if null fs then "" else " " <> intercalate " and " (feature <$> fs)
  ]
groupHead (ScopeHead a b) = mconcat
  [ "@scope"
  , maybe "" (\s -> " (" <> selector compact s <> ")") a
  , maybe "" (\s -> " to (" <> selector compact s <> ")") b
  ]
groupHead StartingStyleHead = "@starting-style"

-- | A @\@supports@ condition.  Each operand is parenthesized, so
-- conditions nest without ambiguity.

supportsCondition :: Supports -> Builder
supportsCondition c =
  case c of
    SupportsDeclaration rs -> intercalate " and " (decl <$> (collect =<< mapMaybe property rs))
    SupportsSelector s     -> "selector(" <> selector compact s <> ")"
    SupportsNot s          -> "not " <> paren s
    SupportsAnd ss         -> intercalate " and " (paren <$> ss)
    SupportsOr ss          -> intercalate " or " (paren <$> ss)
  where
    paren s@(SupportsDeclaration [_]) = supportsCondition s
    paren s@(SupportsSelector _)      = supportsCondition s
    paren s                           = "(" <> supportsCondition s <> ")"
    decl (KeyValRep _ k v) = "(" <> fromText k <> ": " <> fromText v <> ")"
    decl (Warning _)       = mempty
    property (Property m k v) = Just (m, k, v)
    property _                = Nothing

face :: Config -> [Rule] -> Builder
face cfg rs = mconcat
  [ "@font-face"
  , rules cfg [] rs
  ]

-- | Render a scope.  Each run of consecutive properties becomes one
-- block, and the blocks and the scope's other rules (nested rules, media
-- queries, keyframes and font faces) are emitted in source order, because
-- the cascade resolves ties by order of appearance: a property written
-- after a nested query still overrides it.  @\@import@s have already
-- been hoisted by 'renderWith'.

rules :: Config -> [App] -> [Rule] -> Builder
rules cfg sel rs = mconcat
  [ rule cfg sel lead
  , newline cfg
  , go rest
  ]
  where (leadRules, rest) = span isProperty rs
        lead = mapMaybe property leadRules
        go [] = mempty
        go xs@(Property {} : _) =
          let (ps, more) = span isProperty xs
           in rule cfg sel (mapMaybe property ps) <> newline cfg <> go more
        go (x : xs) = other x <> go xs
        isProperty (Property {}) = True
        isProperty _             = False
        property (Property m k v) = Just (m, k, v)
        property _                = Nothing
        other    (Nested a ns   ) = rules  cfg (a : sel) ns
        other    (Query q ns    ) = query  cfg q sel ns
        other    (Keyframe fs   ) = kframe cfg fs
        other    (Face ns       ) = face   cfg ns
        other    (Group h ns    ) = group  cfg h sel ns
        other    (Layers ns     ) = "@layer " <> intercalate ", " (map fromText ns) <> ";" <> newline cfg
        other    (PropertyRule n ns) = "@property " <> fromText n <> rules cfg [] ns
        other    (Property {}   ) = mempty
        other    (Import _      ) = mempty

imp :: Config -> Text -> Builder
imp cfg t =
  mconcat
    [ "@import url("
    , fromText (quote t)
    , ");"
    , newline cfg ]

-- | A key-value pair with associated comment.
type KeyVal = ([Modifier], Key (), Value)

rule :: Config -> [App] -> [KeyVal] -> Builder
rule _   _   []    = mempty
rule cfg sel props =
  let xs = collect =<< props
   in mconcat
      [ selector cfg (merger sel)
      , newline cfg
      , lbrace cfg
      , newline cfg
      , properties cfg xs
      , rbrace cfg
      , newline cfg
      ]

merger :: [App] -> Selector
merger []     = "" -- error "this should be fixed!"
merger (x:xs) =
  case x of
    Rule.Child s -> case xs of [] -> s; _  -> merger xs |> s
    Sub        s -> case xs of [] -> s; _  -> merger xs ** s
    Root       s -> s ** merger xs
    Pop        i -> merger (drop i (x:xs))
    Self       f -> case xs of [] -> star `with` f; _ -> merger xs `with` f

data Representation
  = Warning Text
  | KeyValRep [Modifier] Text Text
  deriving (Show)

keys :: [Representation] -> [Text]
keys = mapMaybe f
  where
    f (KeyValRep _ k _) = Just k
    f _                 = Nothing

collect :: KeyVal -> [Representation]
collect (ms, Key ky, Value vl) = case (ky, vl) of
    ( Plain    k  , Plain    v  ) -> [prop k v]
    ( Prefixed ks , Plain    v  ) -> flip map ks $ \(p, k) -> prop (p <> k) v
    ( Plain    k  , Prefixed vs ) -> flip map vs $ \(p, v) -> prop k (p <> v)
    ( Prefixed ks , Prefixed vs ) -> flip map ks $ \(p, k) -> (Warning (p <> k) `maybe` (prop (p <> k) . mappend p)) (lookup p vs)
  where prop k v = KeyValRep ms k v

properties :: Config -> [Representation] -> Builder
properties cfg xs =
  let width     = 1 + maximum (Text.length <$> keys xs)
      ind       = indentation cfg
      new       = newline cfg
      finalSemi = if finalSemicolon cfg then ";" else ""
   in (<> new) $ (<> finalSemi) $ intercalate (";" <> new) $ flip map xs $ \p ->
        case p of
          Warning w -> if warn cfg
                    then ind <> "/* no value for " <> fromText w <> " */" <> new
                    else mempty
          KeyValRep ms k v ->
            let pad = if align cfg
                      then fromText (Text.replicate (width - Text.length k) " ")
                      else ""
                imptant = maybe "" ((" " <>) . fromText) . foldMap _Important $ ms
                comm = case (foldMap _Comment ms, comments cfg) of
                  (Just c, True) -> " /* " <> fromText (Text.replace "*/" "* /" (unCommentText c)) <> " */"
                  _              -> mempty
             in mconcat [ind, fromText k, pad, ":", sep cfg, fromText v, imptant, comm]

selector :: Config -> Selector -> Builder
selector Config { lbrace = "", rbrace = "" } = rec
  where rec _ = ""
selector cfg = intercalate ("," <> newline cfg) . rec
  where rec (In (SelectorF (Refinement ft) p)) = (<> foldMap predicate (sort ft)) <$>
          case p of
            Star           -> if null ft then ["*"] else [""]
            Elem t         -> [fromText t]
            Child      a b -> ins " > " <$> rec a <*> rec b
            Deep       a b -> ins " "   <$> rec a <*> rec b
            Adjacent   a b -> ins " + " <$> rec a <*> rec b
            Sibling    a b -> ins " ~ " <$> rec a <*> rec b
            Combined   a b -> rec a ++ rec b
          where ins s a b = a <> s <> b

predicate :: Predicate -> Builder
predicate ft = mconcat $
  case ft of
    Id           a   -> [ "#" , fromText a                                             ]
    Class        a   -> [ "." , fromText a                                             ]
    Attr         a   -> [ "[" , fromText a,                     "]"                    ]
    AttrVal      a v -> [ "[" , fromText a,  "=", str v, "]" ]
    AttrBegins   a v -> [ "[" , fromText a, "^=", str v, "]" ]
    AttrEnds     a v -> [ "[" , fromText a, "$=", str v, "]" ]
    AttrContains a v -> [ "[" , fromText a, "*=", str v, "]" ]
    AttrSpace    a v -> [ "[" , fromText a, "~=", str v, "]" ]
    AttrHyph     a v -> [ "[" , fromText a, "|=", str v, "]" ]
    Pseudo       a   -> [ ":" , fromText a                                             ]
    PseudoFunc   a p -> [ ":" , fromText a, "(", intercalate "," (map fromText p), ")" ]
    PseudoElem   a   -> [ "::", fromText a                                             ]
    AttrFlagged  f p -> [ fromLazyText (Lazy.init (toLazyText (predicate p))), " ", fromText f, "]" ]
  where str = fromText . escapeString '\''

