-- |
-- Module      : Validation
-- Description : Pure parsing and validation of raw text input.
--
-- Every piece of text that enters the program — typed by the user OR
-- read from a CSV file — passes through this module.
--
-- All functions here have the shape
--
--     String -> Either String a
--
-- 'Right value' means the input was valid; 'Left message' carries a
-- human-readable explanation of what was wrong. Nothing in this module
-- performs IO, so all of it can be tested directly in GHCi.
module Validation
  ( -- * Individual fields
    parseDate
  , parseYearMonth
  , parseAmount
  , parseTxType
  , parseCategory
  , parseDescription
  , parseInt
  , parseMenuChoice
  , parseCategoryChoice
  , parseKeyword
  , parseYesNo
    -- * Whole records
  , buildTransaction
  , buildBudget
    -- * Small text helpers (also used by other modules)
  , trim
  , lowerCase
  , splitOn
  ) where

import Data.Char  (isDigit, isSpace, toLower)
import Data.List  (find)
import Text.Read  (readMaybe)

import Money
import Types

------------------------------------------------------------------------
-- Text helpers
------------------------------------------------------------------------

-- | Remove leading and trailing whitespace (function composition).
trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Convert a whole string to lower case: 'map' applies 'toLower'
-- to every character.
lowerCase :: String -> String
lowerCase = map toLower

-- | Split a string on a separator character. RECURSION:
--
-- >>> splitOn '-' "05-11-2026"
-- ["05","11","2026"]
--
-- 'break' returns the part before the first separator and the rest.
-- If the rest is empty we are done (base case); otherwise we drop the
-- separator and split the remainder recursively.
splitOn :: Char -> String -> [String]
splitOn sep s = case break (== sep) s of
  (chunk, [])       -> [chunk]
  (chunk, _ : rest) -> chunk : splitOn sep rest

-- | Turn a 'Maybe' into an 'Either' by supplying the error message to
-- use for 'Nothing'. Written with backticks it reads naturally:
--     mkDate d m y `orError` "not a real date"
orError :: Maybe a -> String -> Either String a
orError (Just x) _   = Right x
orError Nothing  msg = Left msg

------------------------------------------------------------------------
-- Numbers
------------------------------------------------------------------------

-- | Parse a non-negative whole number.
--
-- We check for digits first because 'readMaybe' alone would accept
-- things like "  -3" or "(4)".
parseInt :: String -> Either String Int
parseInt raw
  | null s             = Left "Please enter a number"
  | not (all isDigit s) = Left ("'" ++ s ++ "' is not a whole number")
  | length s > 9       = Left "Number is too large"
  | otherwise          = readMaybe s `orError` ("'" ++ s ++ "' is not a whole number")
  where
    s = trim raw

-- | Parse a menu choice that must lie between @lo@ and @hi@.
-- Uses the 'Either' MONAD: if 'parseInt' fails, the error is passed on
-- and the range check never runs.
parseMenuChoice :: Int -> Int -> String -> Either String Int
parseMenuChoice lo hi raw = do
  n <- parseInt raw
  if n >= lo && n <= hi
    then Right n
    else Left ("Please choose a number from " ++ show lo ++ " to " ++ show hi)

------------------------------------------------------------------------
-- Dates  (DD-MM-YYYY)
------------------------------------------------------------------------

-- | Parse a date written as DD-MM-YYYY (single-digit day/month allowed).
--
-- >>> fmap formatDate (parseDate "5-3-2026")
-- Right "05-03-2026"
-- >>> parseDate "30-02-2026"
-- Left "30-02-2026 is not a real calendar date"
--
-- PATTERN MATCHING on the list produced by 'splitOn': exactly three
-- parts are required, anything else falls to the wildcard case.
parseDate :: String -> Either String Date
parseDate raw = case splitOn '-' s of
  [ds, ms, ys]
    | all validPart [ds, ms] && length ys == 4 && all isDigit ys -> do
        d <- parseInt ds
        m <- parseInt ms
        y <- parseInt ys
        mkDate d m y `orError` (s ++ " is not a real calendar date")
  _ -> Left ("'" ++ s ++ "' is not in DD-MM-YYYY format (example: 05-11-2026)")
  where
    s = trim raw
    validPart p = not (null p) && length p <= 2 && all isDigit p

-- | Parse a month written as MM-YYYY, e.g. "11-2026".
parseYearMonth :: String -> Either String YearMonth
parseYearMonth raw = case splitOn '-' s of
  [ms, ys]
    | length ys == 4 -> do
        m <- parseInt ms
        y <- parseInt ys
        if m >= 1 && m <= 12 && y >= 1900 && y <= 2100
          then Right (YearMonth y m)
          else Left (s ++ " is not a valid month")
  _ -> Left ("'" ++ s ++ "' is not in MM-YYYY format (example: 11-2026)")
  where
    s = trim raw

------------------------------------------------------------------------
-- Money
------------------------------------------------------------------------

-- | The largest single amount we accept: Rs. 1,00,00,000 (one crore).
-- Anything larger is almost certainly a typing mistake.
maxAmount :: Money
maxAmount = fromRupees 10000000

-- | Parse a transaction or budget amount. On top of 'parseMoney'
-- (which checks the FORMAT), this enforces the BUSINESS RULES:
-- the amount must be positive and not absurdly large.
--
-- GUARDS inside a 'case' choose the outcome.
parseAmount :: String -> Either String Money
parseAmount raw = case parseMoney raw of
  Left err -> Left err
  Right m
    | not (isPositive m) -> Left "Amount must be greater than zero"
    | m > maxAmount      -> Left ("Amount cannot exceed " ++ formatMoney maxAmount)
    | otherwise          -> Right m

------------------------------------------------------------------------
-- Transaction type, category, description
------------------------------------------------------------------------

-- | Accepts "income", "i", "expense", "e" in any letter case.
parseTxType :: String -> Either String TxType
parseTxType raw = case lowerCase (trim raw) of
  "income"  -> Right Income
  "i"       -> Right Income
  "expense" -> Right Expense
  "e"       -> Right Expense
  other     -> Left ("'" ++ other ++ "' is not a transaction type (use Income or Expense)")

-- | Match a category by name, ignoring letter case.
--
-- HIGHER-ORDER FUNCTION + LAMBDA: 'find' takes a predicate (here a
-- lambda) and returns the first category for which it is True, wrapped
-- in 'Maybe'.
parseCategory :: String -> Either String Category
parseCategory raw =
  find (\c -> lowerCase (show c) == wanted) allCategories
    `orError` ("Unknown category '" ++ trim raw ++ "'. Valid categories: "
               ++ unwords (map show allCategories))
  where
    wanted = lowerCase (trim raw)

-- | A description must be non-empty and at most 60 characters.
parseDescription :: String -> Either String String
parseDescription raw
  | null s         = Left "Description cannot be empty"
  | length s > 60  = Left "Description must be at most 60 characters"
  | '\n' `elem` s  = Left "Description cannot contain line breaks"
  | otherwise      = Right s
  where
    s = trim raw

-- | Business rule: e.g. Salary cannot be recorded as an Expense.
checkCategoryMatchesType :: TxType -> Category -> Either String ()
checkCategoryMatchesType t c
  | isAllowedFor t c = Right ()
  | otherwise        = Left (show c ++ " is not a valid category for " ++ show t
                             ++ ". Allowed: " ++ unwords (map show (categoriesFor t)))

-- | Choose a category from a numbered list, either by its number or by
-- typing its name.
--
-- 'drop (n - 1)' followed by pattern matching is a SAFE way to index a
-- list: an out-of-range number gives an empty list, never a crash
-- (unlike the partial operator '!!').
parseCategoryChoice :: [Category] -> String -> Either String Category
parseCategoryChoice options raw = case parseInt raw of
  Right n -> case drop (n - 1) options of
    (c : _) | n >= 1 -> Right c
    _                -> Left ("Please choose a number from 1 to " ++ show (length options))
  Left _ -> do
    c <- parseCategory raw
    if c `elem` options
      then Right c
      else Left (show c ++ " cannot be used here. Choose one of the listed categories.")

-- | A search keyword must contain at least one non-space character.
parseKeyword :: String -> Either String String
parseKeyword raw
  | null s    = Left "Please type a word to search for"
  | otherwise = Right s
  where
    s = trim raw

-- | Accepts y / yes / n / no in any letter case.
parseYesNo :: String -> Either String Bool
parseYesNo raw = case lowerCase (trim raw) of
  "y"   -> Right True
  "yes" -> Right True
  "n"   -> Right False
  "no"  -> Right False
  _     -> Left "Please answer y or n"

------------------------------------------------------------------------
-- Whole records
------------------------------------------------------------------------

-- | Build a complete, validated 'Transaction' from raw text fields.
--
-- THE EITHER MONAD IN ACTION: each line of the do-block can fail.
-- The first failure stops the whole computation and its 'Left' message
-- becomes the result — no nested if/case needed. If every step
-- succeeds, the final 'pure' wraps the transaction in 'Right'.
--
-- This one function is used BOTH for keyboard input (Main) and for
-- CSV rows (Storage), so the same rules apply everywhere.
buildTransaction
  :: Int      -- ^ transaction ID
  -> String   -- ^ date        (DD-MM-YYYY)
  -> String   -- ^ amount      (e.g. 1250.50)
  -> String   -- ^ type        (Income / Expense)
  -> String   -- ^ category    (e.g. Food)
  -> String   -- ^ description
  -> Either String Transaction
buildTransaction newId dateS amountS typeS categoryS descS = do
  date     <- parseDate dateS
  amount   <- parseAmount amountS
  ty       <- parseTxType typeS
  category <- parseCategory categoryS
  checkCategoryMatchesType ty category
  desc     <- parseDescription descS
  pure Transaction
    { txId          = newId
    , txDate        = date
    , txAmount      = amount
    , txType        = ty
    , txCategory    = category
    , txDescription = desc
    }

-- | Build a validated 'Budget' from raw text (month as MM-YYYY).
-- Budgets only make sense for expense categories.
buildBudget :: String -> String -> String -> Either String Budget
buildBudget monthS categoryS limitS = do
  ym       <- parseYearMonth monthS
  category <- parseCategory categoryS
  checkCategoryMatchesType Expense category
  limit    <- parseAmount limitS
  pure (Budget ym category limit)
