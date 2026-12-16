{-# LANGUAGE OverloadedStrings, GeneralizedNewtypeDeriving #-}
module Clay.Property where

import Control.Arrow (second)
import Data.Fixed (Fixed, HasResolution (resolution), showFixed)
import Data.List (partition, sort)
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Maybe
import Data.String
import Data.Char (isDigit, isHexDigit, ord)
import Data.Text (Text)
import qualified Data.Text as Text
import Numeric (showHex)

data Prefixed = Prefixed { unPrefixed :: [(Text, Text)] } | Plain { unPlain :: Text }
  deriving (Show, Eq)

instance IsString Prefixed where
  fromString s = Plain (fromString s)

instance Semigroup Prefixed where
  (<>) = merge

instance Monoid Prefixed where
  mempty  = ""
  mappend = (<>)

merge :: Prefixed -> Prefixed -> Prefixed
merge (Plain    x ) (Plain    y ) = Plain (x <> y)
merge (Plain    x ) (Prefixed ys) = Prefixed (map (second (x <>)) ys)
merge (Prefixed xs) (Plain    y ) = Prefixed (map (second (<> y)) xs)
merge (Prefixed xs) (Prefixed ys) =
  let kys = map fst ys
      kxs = map fst xs
   in Prefixed $ zipWith (\(p, a) (_, b) -> (p, a <> b))
        (sort (fst (partition ((`elem` kys) . fst) xs)))
        (sort (fst (partition ((`elem` kxs) . fst) ys)))

plain :: Prefixed -> Text
plain (Prefixed xs) = "" `fromMaybe` lookup "" xs
plain (Plain    p ) = p

-------------------------------------------------------------------------------
-- $strings
--
-- Text reaches the CSS output in one of two languages:
--
-- * /Data/ is the characters the browser should end up with.  Ordinary
--   'Text' arguments are data, and Clay encodes them for the place they
--   appear in: @\"a\\\"b\"@ for a string, @a\\\"b@ for an identifier.
--
-- * /Source/ is text already written in CSS syntax, which the browser
--   decodes.  In source the six characters @\\f101@ stand for the single
--   character U+F101.
--
-- Mixing the two up either injects CSS (data spliced in as source) or
-- garbles text (source escaped again as data), so they are kept apart by
-- type where a caller may want either.

-- | Serialize data as a double-quoted CSS string.  Every character in the
-- text stands for itself: backslashes and quotes are escaped.

quote :: Text -> Text
quote = escapeString '"'

-- | Serialize data as a CSS string in the given quote character
-- (CSSOM, \"serialize a string\").

escapeString :: Char -> Text -> Text
escapeString q t = Text.singleton q <> escapeStringBody q t <> Text.singleton q

-- | Escape data for use between the given quotes of a CSS string.  The
-- result never ends in an unterminated escape, so results can be
-- concatenated safely.

escapeStringBody :: Char -> Text -> Text
escapeStringBody q = Text.concatMap esc
  where
    esc c
      | c == '\0'                         = "\xFFFD"
      | c < ' ' || c == '\DEL'            = hexEscape c
      | c == q || c == '\\'               = Text.pack ['\\', c]
      | otherwise                         = Text.singleton c

-- | Make source text safe to place between double quotes, keeping its
-- escapes.  Valid escapes such as @\\f101@ and @\\\"@ are passed through,
-- and only what would end or break the string is repaired: a bare @\"@,
-- a newline, and a backslash at the end of the text or before a newline.
-- A hex escape at the end of the text gets its terminating space, so a
-- following hex digit or space can't be absorbed into it when bodies are
-- concatenated.

repairStringBody :: Text -> Text
repairStringBody = Text.concat . go . Text.unpack
  where
    go ('\\' : cs) =
      case span isHexDigit (take 6 cs) of
        ([], c : cs') | not (isNewline c) -> Text.pack ['\\', c] : go cs'
        ([], _)       -> "\\\\" : go cs
        (hs, _)       ->
          let esc = Text.pack ('\\' : hs)
           in case drop (length hs) cs of
                '\r' : '\n' : rest     -> (esc <> " ") : go rest
                w : rest | isSpace' w  -> (esc <> " ") : go rest
                []                     -> [esc <> " "]
                rest                   -> esc : go rest
    go ('"' : cs)  = "\\\"" : go cs
    go (c   : cs)
      | isNewline c = "\\a " : go cs
      | c == '\0'   = "\xFFFD" : go cs
      | otherwise   = Text.singleton c : go cs
    go []          = []
    isNewline c = c == '\n' || c == '\r' || c == '\f'
    isSpace' c  = c == ' ' || c == '\t' || isNewline c

-- | Serialize text as a CSS identifier, so that it is read back as a single
-- name however it is spelt (CSSOM, \"serialize an identifier\").  For
-- example @md:flex@ becomes @md\\:flex@ and @2col@ becomes @\\32 col@.

escapeIdentifier :: Text -> Text
escapeIdentifier = serializeIdent . map IdentChar . Text.unpack

-- | Make source text safe to use as a CSS identifier, keeping its escapes.
-- Valid escapes such as @\\:@ and @\\31 @ are passed through, and every
-- other character is escaped as in 'escapeIdentifier', so the result is
-- always read back as one identifier.  A hex escape at the end gets its
-- terminating space, so a following combinator can't be absorbed into it.

repairIdentifier :: Text -> Text
repairIdentifier = serializeIdent . go . Text.unpack
  where
    go ('\\' : cs) =
      case span isHexDigit (take 6 cs) of
        ([], c : cs') | not (isNewline c) -> IdentEscape (Text.pack ['\\', c]) : go cs'
        ([], _)       -> IdentChar '\\' : go cs
        (hs, _)       ->
          let esc  = IdentEscape (Text.pack ('\\' : hs ++ " "))
              rest = drop (length hs) cs
           in case rest of
                '\r' : '\n' : rest'    -> esc : go rest'
                w : rest' | isSpace' w -> esc : go rest'
                _                      -> esc : go rest
    go (c : cs) = IdentChar c : go cs
    go []       = []
    isNewline c = c == '\n' || c == '\r' || c == '\f'
    isSpace' c  = c == ' ' || c == '\t' || isNewline c

-- | A piece of an identifier: a character of data, or an escape sequence
-- already in source form.

data IdentPiece = IdentChar Char | IdentEscape Text

serializeIdent :: [IdentPiece] -> Text
serializeIdent [IdentChar '-'] = "\\-"
serializeIdent ps = Text.concat (zipWith esc [0 :: Int ..] ps)
  where
    firstIsDash = case ps of IdentChar '-' : _ -> True; _ -> False
    esc _ (IdentEscape t) = t
    esc i (IdentChar c)
      | c == '\0'                          = "\xFFFD"
      | c < ' ' || c == '\DEL'             = hexEscape c
      | isDigit c && i == 0                = hexEscape c
      | isDigit c && i == 1 && firstIsDash = hexEscape c
      | c >= '\x80' || c == '-' || c == '_' || isAsciiAlphaNum c
                                           = Text.singleton c
      | otherwise                          = Text.pack ['\\', c]
    isAsciiAlphaNum c = isDigit c || ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')

-- | A CSS identifier, such as a class or id name.  It holds the identifier
-- in source form, always escaped so that it reads back as a single name.
-- Build one from data with 'ident' (or a string literal, via 'IsString'),
-- or from source with 'preEscapedIdent'.

newtype Ident = IdentSource { identSource :: Text }
  deriving (Show, Eq)

-- | An identifier whose characters are data: @ident \"md:flex\"@ is the
-- single name @md:flex@, rendered as @md\\:flex@.

ident :: Text -> Ident
ident = IdentSource . escapeIdentifier

-- | An identifier written in CSS source syntax, whose escapes the browser
-- decodes: @preEscapedIdent \"md\\\\:flex\"@ is also the name @md:flex@.
-- Characters that are not allowed in an identifier are still escaped, so
-- the result can't be read as more than one name.

preEscapedIdent :: Text -> Ident
preEscapedIdent = IdentSource . repairIdentifier

-- | String literals are data, as with 'ident'.

instance IsString Ident where
  fromString = ident . fromString

instance Val Ident where
  value = Value . Plain . identSource

hexEscape :: Char -> Text
hexEscape c = "\\" <> Text.pack (showHex (ord c) "") <> " "

-------------------------------------------------------------------------------

newtype Key a = Key { unKeys :: Prefixed }
  deriving (Show, Semigroup, Monoid, IsString)

cast :: Key a -> Key ()
cast (Key k) = Key k

-------------------------------------------------------------------------------

newtype Value = Value { unValue :: Prefixed }
  deriving (Show, Semigroup, Monoid, IsString, Eq)

class Val a where
  value :: a -> Value

instance Val Text where
  value t = Value (Plain t)

-- | A CSS string value, rendered in double quotes.  It holds the body of
-- the string as source text, always in a form that is safe to quote and
-- to concatenate.  Build one from data with 'literal' (or a string
-- literal, via 'IsString'), or from source with 'preEscapedLiteral'.

newtype Literal = LiteralBody { literalBody :: Text }
  deriving (Show, Eq, Semigroup, Monoid)

-- | A string whose characters are data: @literal \"\\\\f101\"@ displays
-- the five characters @\\f101@.

literal :: Text -> Literal
literal = LiteralBody . escapeStringBody '"'

-- | A string written in CSS source syntax, whose escapes the browser
-- decodes: @preEscapedLiteral \"\\\\f101\"@ displays U+F101.  Anything
-- that would end or break the string is still escaped, so the result
-- can't escape its quotes.  For a code point, @literal \"\\xf101\"@ is an
-- alternative that needs no CSS escape.

preEscapedLiteral :: Text -> Literal
preEscapedLiteral = LiteralBody . repairStringBody

-- | String literals are data, as with 'literal'.

instance IsString Literal where
  fromString = literal . fromString

instance Val Literal where
  value (LiteralBody b) = Value (Plain ("\"" <> b <> "\""))

instance Val Integer where
  value = fromString . show

data E5 = E5
instance HasResolution E5 where resolution _ = 100000

instance Val Value where
  value = id

instance Val a => Val (Maybe a) where
  value Nothing  = ""
  value (Just a) = value a

instance (Val a, Val b) => Val (a, b) where
  value (a, b) = value a <> " " <> value b

instance (Val a, Val b) => Val (Either a b) where
  value (Left  a) = value a
  value (Right a) = value a

instance Val a => Val [a] where
  value xs = intercalate "," (map value xs)

instance Val a => Val (NonEmpty a) where
  value = value . toList

intercalate :: Monoid a => a -> [a] -> a
intercalate _ []     = mempty
intercalate s (x:xs) = foldl (\a b -> a `mappend` s `mappend` b) x xs

-------------------------------------------------------------------------------

-- | A number type to represent the CSS @number@ type.
--   It has fixed precision, supporting up to 5 decimal places.
newtype Number = Number { unNumber :: Fixed E5 }
  deriving (Enum, Eq, Fractional, Num, Ord, Read, Real, RealFrac, Show)

instance Val Number where
  value = Value . Plain . cssNumberText

cssNumberText :: Number -> Text
cssNumberText = fromString . showFixed True . unNumber

-------------------------------------------------------------------------------

-- | A comma separated list, or the given value when the list is empty.
-- An empty value is invalid CSS, so list properties use this to render
-- their initial value (often @none@) for @[]@ instead.

listOr :: Val a => Value -> [a] -> Value
listOr d [] = d
listOr _ xs = value xs

noCommas :: Val a => [a] -> Value
noCommas xs = intercalate " " (map value xs)

infixr !

(!) :: a -> b -> (a, b)
(!) = (,)

