-- | Amounts of money as a budget's pages write them (WP5.142 of
-- docs/PLAN.md): a whole number of minor units, read from the text of a
-- table's cell and written back into one.
--
-- An amount is never a floating number. @42.50@ in a currency with two
-- minor digits is the 'Integer' 4250. The reader takes what people type by
-- hand: a comma or a point as the decimal mark, groups of thousands, a
-- sign, and the sheet's currency code after the number. The writer writes
-- one spelling only, @-1234.50@: an ASCII minus, no groups, a point and
-- exactly the currency's minor digits, and no code.
--
-- Every currency has two minor digits for now ('minorDigits'). No
-- maintained package on Hackage gives a currency's minor digits and builds
-- on the wasm backend, and the wiki writes no table of its own. A currency
-- is a code the sheet names, read and kept ('Currency').
module Wiki.Plugin.Budget.Amount
  ( -- * Currencies
    Currency
  , currencyCode
  , readCurrency
  , minorDigits

    -- * Amounts
  , readAmount
  , writeAmount
  , largestAmount
  , mostDigits
  )
where

import Data.Char (isAsciiLower, isAsciiUpper)
import Data.Text qualified as T
import Protolude

-- | 'Currency' is the currency a sheet names in its settings: an ISO 4217
-- code, three ASCII letters in upper case (@PLN@). The wiki keeps the
-- code and checks no list of codes: a code it does not know is a currency
-- all the same.
newtype Currency = Currency Text
  deriving stock (Eq, Ord, Show)

-- | The code of a currency, @PLN@.
currencyCode :: Currency -> Text
currencyCode (Currency code) = code

-- | A currency read from a sheet's settings: three ASCII letters, in either
-- case, with white space around them. The letters are checked as written,
-- before their case is changed: @uſd@ is no code, though @ſ@ in upper
-- case is @S@. The code is kept in upper case. Anything else names no
-- currency.
readCurrency :: Text -> Maybe Currency
readCurrency t = do
  let written = T.strip t
  guard (T.length written == 3 && T.all (\c -> isAsciiUpper c || isAsciiLower c) written)
  Just (Currency (T.toUpper written))

-- | How many minor digits a sheet's amounts have: two, for every currency
-- and for none. A currency with no minor unit (JPY) or with three (KWD)
-- has two here too: see the module's header for why.
minorDigits :: Maybe Currency -> Int
minorDigits _ = 2

-- | The most digits an amount may have, the whole part and the minor part
-- together.
mostDigits :: Int
mostDigits = 15

-- | The largest amount, in minor units, that 'writeAmount' writes with at
-- most 'mostDigits' digits, and that 'readAmount' reads: @10^15 - 1@. The
-- smallest is its negation.
largestAmount :: Integer
largestAmount = 10 ^ mostDigits - 1

-- | An amount read from a cell's text, in minor units: the text with white
-- space around it, an optional sign (@-@, the minus sign U+2212, or @+@),
-- a number, and optionally a space (or a no-break space, U+00A0 or
-- U+202F) and the sheet's currency code (in either case). The first argument is the currency's minor digits.
--
-- The number is a whole part, then optionally a decimal mark and one to
-- that many digits. The decimal mark is the last @.@ or @,@ of the number
-- when one to that many digits follow it and nothing else; otherwise the
-- number has no decimal part. The whole part is digits, or groups of three
-- digits after a first group of one to three, all cut by the same
-- separator: a space, a no-break space (U+00A0 or U+202F), an apostrophe,
-- or the one of @.@ and @,@ that is not the decimal mark. Without a
-- decimal mark, the comma may cut groups and the point may not: @1,234@ is
-- 1234 whole units, and @1.234@ is no amount, since a point followed by
-- three digits may as well be a decimal mark. ASCII digits only. The
-- amount, in minor units, is at most 'largestAmount' either way, so
-- every spelling of one amount is read or refused alike.
--
-- With two minor digits, @42,50@, @42.5@, @1 234,50@, @1.234,50@,
-- @1,234.50@, @−5@, @+5@ and @42,50 PLN@ are read; @4,2,1@, @42.505@,
-- @1e3@ and @abc@ are not.
readAmount :: Int -> Maybe Currency -> Text -> Maybe Integer
readAmount m currency cell = do
  let written = withoutCode (T.strip cell)
  (negative, number) <- case T.uncons written of
    Just (c, rest) | c == '-' || c == '\x2212' -> Just (True, rest)
    Just ('+', rest) -> Just (False, rest)
    _ -> Just (False, written)
  let (mark, whole, minor) = splitMark number
  wholeDigits <- grouped mark whole
  -- Leading zeros do not count. More digits than the largest amount has
  -- in whole units are refused before they are summed.
  let significant = T.dropWhile (== '0') wholeDigits
  guard (T.length significant <= mostDigits)
  let value = digitsValue significant * 10 ^ m + digitsValue minor * 10 ^ (m - T.length minor)
  guard (value <= largestAmount)
  Just (if negative then negate value else value)
  where
    -- The currency's code at the end, after a space or a no-break space,
    -- taken off.
    withoutCode t = case currency of
      Just (Currency code)
        | after <- T.takeWhileEnd (not . isSpace') t
        , before <- T.dropEnd (T.length after) t
        , readCurrency after == Just (Currency code)
        , not (T.null (T.strip before)) ->
            T.strip before
      _ -> t
    isSpace' c = c `elem` [' ', '\x00A0', '\x202F']
    -- The decimal mark, the whole part and the minor digits.
    splitMark :: Text -> (Maybe Char, Text, Text)
    splitMark number = case T.breakOnEnd "." number `latest` T.breakOnEnd "," number of
      Just (before, after)
        | m > 0
        , not (T.null after)
        , T.length after <= m
        , T.all isDigit after ->
            (T.unsnoc before <&> snd, T.dropEnd 1 before, after)
      _ -> (Nothing, number, "")
    -- Of two splits at the last point and at the last comma, the one
    -- further right, when either mark is there at all.
    latest (beforePoint, afterPoint) (beforeComma, afterComma)
      | T.null beforePoint && T.null beforeComma = Nothing
      | T.length beforePoint >= T.length beforeComma = Just (beforePoint, afterPoint)
      | otherwise = Just (beforeComma, afterComma)

-- | The digits of a whole part, without its separators, when it is plain
-- digits or groups of three cut by one separator; the decimal mark found
-- decides which of @.@ and @,@ may cut groups.
grouped :: Maybe Char -> Text -> Maybe Text
grouped mark whole
  | not (T.null whole), T.all isDigit whole = Just whole
  | otherwise = do
      separator <- T.find (not . isDigit) whole
      guard (separator `elem` separators)
      first' : rest <- Just (T.split (== separator) whole)
      guard (T.length first' `elem` [1, 2, 3] && T.all isDigit first')
      guard (not (null rest) && all (\g -> T.length g == 3 && T.all isDigit g) rest)
      Just (T.concat (first' : rest))
  where
    separators =
      [' ', '\x00A0', '\x202F', '\''] <> case mark of
        Just '.' -> [',']
        Just ',' -> ['.']
        _ -> [',']

-- | The value of some ASCII digits, as an 'Integer' throughout, so that
-- fifteen digits do not overflow the 32-bit 'Int' of the wasm backend.
digitsValue :: Text -> Integer
digitsValue = T.foldl' (\n c -> n * 10 + toInteger (ord c - ord '0')) 0

-- | An amount written as the wiki writes one: an ASCII minus for a
-- negative amount, the whole part without groups, then a point and
-- exactly that many minor digits (none and no point for a currency without
-- minor digits), and no code: @-1234.50@ for -123450 with two minor
-- digits. 'readAmount' reads it back as the same amount when it is within
-- 'largestAmount'.
writeAmount :: Int -> Integer -> Text
writeAmount m n =
  let (whole, minor) = abs n `quotRem` (10 ^ m)
      minorText = T.justifyRight m '0' (show minor)
   in (if n < 0 then "-" else "") <> show whole <> (if m > 0 then "." <> minorText else "")
