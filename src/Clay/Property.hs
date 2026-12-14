{-# LANGUAGE OverloadedStrings, GeneralizedNewtypeDeriving #-}
module Clay.Property where

import Control.Arrow (second)
import Data.Fixed (Fixed, HasResolution (resolution), showFixed)
import Data.List (partition, sort)
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Maybe
import Data.String
import Data.Char (isDigit, ord)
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

-- | Wrap text in double quotes to make a CSS string.  Backslash escapes
-- already in the text (such as @\\\\f101@ for an icon font code point) are
-- passed through, so the text is CSS string content rather than raw data.
-- Anything that would end or break the string is escaped: a bare @\"@, a
-- newline, and a backslash at the end of the text or before a newline.

quote :: Text -> Text
quote t = "\"" <> Text.concat (go (Text.unpack t)) <> "\""
  where
    go ('\\' : c : cs) | not (isNewline c) = Text.pack ['\\', c] : go cs
    go ('\\' : cs)     = "\\\\" : go cs
    go ('"'  : cs)     = "\\\"" : go cs
    go (c    : cs)
      | isNewline c    = "\\a " : go cs
      | c == '\0'      = "\xFFFD" : go cs
      | otherwise      = Text.singleton c : go cs
    go []              = []
    isNewline c = c == '\n' || c == '\r' || c == '\f'

-- | Serialize text as a CSS string in the given quote character, escaping
-- everything that is not literal data (CSSOM, \"serialize a string\").
-- Unlike 'quote', backslashes in the text are escaped too.

escapeString :: Char -> Text -> Text
escapeString q t = Text.singleton q <> Text.concatMap esc t <> Text.singleton q
  where
    esc c
      | c == '\0'                         = "\xFFFD"
      | c < ' ' || c == '\DEL'            = hexEscape c
      | c == q || c == '\\'               = Text.pack ['\\', c]
      | otherwise                         = Text.singleton c

-- | Serialize text as a CSS identifier, so that it is read back as a single
-- name however it is spelt (CSSOM, \"serialize an identifier\").  For
-- example @md:flex@ becomes @md\\:flex@ and @2col@ becomes @\\32 col@.

escapeIdentifier :: Text -> Text
escapeIdentifier t
  | t == "-"  = "\\-"
  | otherwise = Text.concat (zipWith esc [0 :: Int ..] (Text.unpack t))
  where
    firstIsDash = Text.take 1 t == "-"
    esc i c
      | c == '\0'                         = "\xFFFD"
      | c < ' ' || c == '\DEL'            = hexEscape c
      | isDigit c && i == 0               = hexEscape c
      | isDigit c && i == 1 && firstIsDash = hexEscape c
      | c >= '\x80' || c == '-' || c == '_' || isAsciiAlphaNum c
                                          = Text.singleton c
      | otherwise                         = Text.pack ['\\', c]
    isAsciiAlphaNum c = isDigit c || ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')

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

newtype Literal = Literal Text
  deriving (Show, Semigroup, Monoid, IsString)

instance Val Literal where
  value (Literal t) = Value (Plain (quote t))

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

noCommas :: Val a => [a] -> Value
noCommas xs = intercalate " " (map value xs)

infixr !

(!) :: a -> b -> (a, b)
(!) = (,)

