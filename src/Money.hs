-- |
-- Module      : Money
-- Description : Exact currency arithmetic using integer paise.
--
-- WHY THIS MODULE EXISTS
-- Floating-point numbers cannot represent most decimal fractions exactly
-- (in GHCi, 0.1 + 0.2 == 0.3 is False). For money that is unacceptable, so
-- every amount is stored as a whole number of PAISE (Rs. 1 = 100 paise)
-- inside an 'Integer', which never overflows and never rounds.
--
-- The 'Money' constructor is NOT exported. Other modules can only create
-- money through the functions below, so an invalid representation can
-- never be built by accident. This is called an /abstract data type/.
module Money
  ( Money               -- the type only, not its constructor
  , fromPaise
  , toPaise
  , fromRupees
  , zeroMoney
  , addMoney
  , subtractMoney
  , sumMoney
  , scaleMoney
  , divideMoney
  , percentage
  , isPositive
  , percentOf
  , roundUpTo
  , formatMoney
  , showMoneyPlain
  , parseMoney
  ) where

import Data.Char (isDigit, digitToInt, isSpace)

-- | A 'newtype' wraps exactly one value. It costs nothing at runtime but
-- the compiler treats 'Money' as a different type from 'Integer', so we
-- can never accidentally add a transaction ID to an amount.
--
-- We derive 'Eq' and 'Ord' so amounts can be compared and sorted.
newtype Money = Money Integer
  deriving (Eq, Ord, Show)

-- | Combining two amounts by addition is associative, so 'Money' is a
-- 'Semigroup'. This lets us write @a <> b@.
instance Semigroup Money where
  Money a <> Money b = Money (a + b)

-- | Zero is the identity for addition, so 'Money' is also a 'Monoid'.
-- This gives us 'mconcat' and 'foldMap' for free, e.g.
-- @foldMap txAmount transactions@ adds up every amount.
instance Monoid Money where
  mempty = Money 0

-- NOTE: we deliberately do NOT make Money an instance of 'Num'.
-- 'Num' would allow @money * money@, which has no meaning (rupees squared).
-- Only meaningful operations are provided.

------------------------------------------------------------------------
-- Construction and conversion
------------------------------------------------------------------------

-- | Build money from paise. @fromPaise 125050@ is Rs. 1,250.50
fromPaise :: Integer -> Money
fromPaise = Money

-- | Extract the raw paise value.
toPaise :: Money -> Integer
toPaise (Money p) = p            -- pattern matching unwraps the newtype

-- | Build money from whole rupees. @fromRupees 500@ is Rs. 500.00
fromRupees :: Integer -> Money
fromRupees r = Money (r * 100)

zeroMoney :: Money
zeroMoney = mempty

------------------------------------------------------------------------
-- Arithmetic (all pure)
------------------------------------------------------------------------

addMoney :: Money -> Money -> Money
addMoney = (<>)

-- | @subtractMoney a b@ is @a - b@. The result may be negative
-- (for example an overspent budget or a negative balance).
subtractMoney :: Money -> Money -> Money
subtractMoney (Money a) (Money b) = Money (a - b)

-- | Total of a list of amounts. 'mconcat' folds the list with '<>'
-- starting from 'mempty'. An empty list correctly gives zero.
sumMoney :: [Money] -> Money
sumMoney = mconcat

-- | Multiply an amount by a whole number, e.g. "2 times the average".
scaleMoney :: Integer -> Money -> Money
scaleMoney k (Money p) = Money (k * p)

-- | Divide an amount into @n@ equal parts (used for averages).
-- Dividing by zero is impossible, so we return 'Nothing' instead of
-- crashing. The caller is forced by the type system to handle that case.
divideMoney :: Money -> Int -> Maybe Money
divideMoney (Money p) n
  | n <= 0    = Nothing
  | otherwise = Just (Money (p `div` toInteger n))

-- | @percentage part whole@: what percent of @whole@ is @part@?
-- Uses integer arithmetic only, so it is exact (rounded down).
-- Returns 'Nothing' when @whole@ is zero (no meaningful percentage).
--
-- >>> percentage (fromRupees 800) (fromRupees 1000)
-- Just 80
percentage :: Money -> Money -> Maybe Integer
percentage (Money part) (Money whole)
  | whole == 0 = Nothing
  | otherwise  = Just ((part * 100) `div` whole)

isPositive :: Money -> Bool
isPositive (Money p) = p > 0

-- | @percentOf pct m@ is pct% of m, rounded down.
--
-- >>> percentOf 20 (fromRupees 5000)
-- Money 100000          -- Rs. 1,000.00
percentOf :: Integer -> Money -> Money
percentOf pct (Money p) = Money ((p * pct) `div` 100)

-- | Round UP to the next multiple of a step, e.g. to the nearest Rs. 500.
-- Used for suggesting tidy budget limits.
--
-- >>> roundUpTo (fromRupees 500) (fromRupees 4267)
-- Money 450000          -- Rs. 4,500.00
roundUpTo :: Money -> Money -> Money
roundUpTo (Money step) (Money p)
  | step <= 0 = Money p
  | otherwise = Money (((p + step - 1) `div` step) * step)

------------------------------------------------------------------------
-- Formatting
------------------------------------------------------------------------

-- | Human-readable form with Indian digit grouping.
--
-- >>> formatMoney (fromPaise 12345678)
-- "Rs. 1,23,456.78"
-- >>> formatMoney (fromPaise (-5000))
-- "-Rs. 50.00"
--
-- We print "Rs." rather than the rupee symbol because the Windows
-- console often cannot display Unicode characters correctly.
formatMoney :: Money -> String
formatMoney (Money p) = sign ++ "Rs. " ++ groupIndian (show rupees) ++ "." ++ pad2 paise
  where
    sign            = if p < 0 then "-" else ""
    (rupees, paise) = abs p `divMod` 100

-- | Plain machine-readable form used in CSV files: "1250.50".
-- 'parseMoney' reads this format back, giving a lossless round trip.
showMoneyPlain :: Money -> String
showMoneyPlain (Money p) = sign ++ show rupees ++ "." ++ pad2 paise
  where
    sign            = if p < 0 then "-" else ""
    (rupees, paise) = abs p `divMod` 100

-- | Always show two digits: 5 -> "05".
pad2 :: Integer -> String
pad2 n
  | n < 10    = '0' : show n
  | otherwise = show n

-- | Indian grouping: the last three digits, then groups of two.
--   "12345678" -> "1,23,45,678"
groupIndian :: String -> String
groupIndian digits
  | length digits <= 3 = digits
  | otherwise          = groupTwos front ++ "," ++ lastThree
  where
    (front, lastThree) = splitAt (length digits - 3) digits

-- | RECURSION: peel off the last two digits, group the rest recursively.
--   Base case: two digits or fewer need no comma.
groupTwos :: String -> String
groupTwos ds
  | length ds <= 2 = ds
  | otherwise      = groupTwos front ++ "," ++ lastTwo
  where
    (front, lastTwo) = splitAt (length ds - 2) ds

------------------------------------------------------------------------
-- Parsing
------------------------------------------------------------------------

-- | Parse a decimal string such as "1250", "1250.5" or "1250.50"
-- into exact paise, WITHOUT ever going through 'Double'.
--
-- Returns 'Left' with a readable message for invalid input.
-- Whether the amount must be positive is a business rule, checked
-- separately in the Validation module.
--
-- >>> parseMoney "1250.5"
-- Right (Money 125050)
-- >>> parseMoney "12a"
-- Left "Amount must contain only digits and an optional decimal point (e.g. 1250.50)"
parseMoney :: String -> Either String Money
parseMoney raw
  | null input           = Left "Amount cannot be empty"
  | take 1 input == "-"  = Left "Amount cannot be negative"
  | otherwise            = case break (== '.') input of
      (whole, "")          -> build whole ""
      (whole, '.' : frac)  -> build whole frac
      (_, _)               -> Left invalidMsg   -- unreachable, keeps -Wall happy
  where
    input = trim raw
    invalidMsg = "Amount must contain only digits and an optional decimal point (e.g. 1250.50)"

    build :: String -> String -> Either String Money
    build whole frac
      | null whole && null frac               = Left invalidMsg
      | not (all isDigit whole)               = Left invalidMsg
      | not (all isDigit frac)                = Left invalidMsg   -- also rejects a second '.'
      | length frac > 2                       = Left "Amount can have at most 2 decimal places"
      | otherwise =
          Right (Money (digitsToInteger whole * 100 + digitsToInteger (take 2 (frac ++ "00"))))

-- | Convert a string of digits to an Integer using a left fold.
-- The lambda multiplies the running total by 10 and adds the next digit:
--   "472" -> ((0*10+4)*10+7)*10+2 = 472
digitsToInteger :: String -> Integer
digitsToInteger = foldl (\acc c -> acc * 10 + toInteger (digitToInt c)) 0

-- | Remove leading and trailing whitespace.
-- FUNCTION COMPOSITION: read right to left — drop leading spaces,
-- reverse, drop (what were) trailing spaces, reverse back.
trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
