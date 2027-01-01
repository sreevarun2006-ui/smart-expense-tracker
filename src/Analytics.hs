-- |
-- Module      : Analytics
-- Description : Pure financial calculations over a list of transactions.
--
-- Every function here is a PURE FUNCTION: given the same transactions
-- it always returns the same result, it changes nothing, and it does no
-- IO. That is why each one can be tested by simply calling it in GHCi.
--
-- The functions are deliberately small and are combined with function
-- composition to build bigger results such as 'financialSummary'.
module Analytics
  ( -- * Totals
    sumBy
  , totalOf
  , totalIncome
  , totalExpenses
  , balance
  , savingsRate
  , savingsPercentage
  , signedAmount
    -- * Categories
  , categorySummary
  , categoryShares
  , highestSpendingCategory
  , largestExpense
    -- * Months
  , summariseMonth
  , monthlySummaries
  , lastNMonths
  , categorySpendingByMonth
  , compareMonths
  , percentChange
  , averageMoney
    -- * Over time
  , runningBalance
    -- * Dashboard
  , financialSummary
  ) where

import Data.List  (sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord   (Down (..))
import qualified Data.Map.Strict as Map

import Money
import Types
import Transactions (onlyType, inMonth, monthsPresent, sortByDate, topByAmount)

------------------------------------------------------------------------
-- Totals
------------------------------------------------------------------------

-- | Total amount of the transactions satisfying a predicate.
--
-- HIGHER-ORDER FUNCTION: the caller decides WHAT to add up by passing
-- a function. Many totals below are just 'sumBy' with a different
-- predicate.
sumBy :: (Transaction -> Bool) -> [Transaction] -> Money
sumBy keep = sumMoney . map txAmount . filter keep

-- | Total of one transaction type.
-- @(== t) . txType@ is a predicate built by FUNCTION COMPOSITION.
totalOf :: TxType -> [Transaction] -> Money
totalOf t = sumBy ((== t) . txType)

totalIncome :: [Transaction] -> Money
totalIncome = totalOf Income

totalExpenses :: [Transaction] -> Money
totalExpenses = totalOf Expense

-- | Income minus expenses (may be negative).
balance :: [Transaction] -> Money
balance txs = subtractMoney (totalIncome txs) (totalExpenses txs)

-- | What percentage of income was saved?
--   savings % = (income - expenses) / income * 100
-- 'Nothing' when there is no income (the rate is undefined).
-- A negative result means the user spent more than they earned.
savingsRate :: Money -> Money -> Maybe Integer
savingsRate income expenses = percentage (subtractMoney income expenses) income

savingsPercentage :: [Transaction] -> Maybe Integer
savingsPercentage txs = savingsRate (totalIncome txs) (totalExpenses txs)

-- | The effect of a transaction on the balance.
-- PATTERN MATCHING on the transaction type: income adds, expense subtracts.
signedAmount :: Transaction -> Money
signedAmount tx = case txType tx of
  Income  -> txAmount tx
  Expense -> subtractMoney zeroMoney (txAmount tx)

------------------------------------------------------------------------
-- Categories
------------------------------------------------------------------------

-- | Total EXPENSE per category, largest first.
--
-- 'Map.fromListWith (<>)' builds a dictionary from (key, value) pairs;
-- when a key appears more than once the values are combined with '<>',
-- which for Money is addition (the Monoid instance from Phase 2).
--
--   [(Food,450), (Rent,9000), (Food,700)]
--      ==>  fromList [(Food,1150), (Rent,9000)]
--
-- Ties are broken by category so the order is always predictable.
categorySummary :: [Transaction] -> [(Category, Money)]
categorySummary txs =
  sortOn (\(c, m) -> (Down m, c))
    . Map.toList
    . Map.fromListWith (<>)
    $ [ (txCategory tx, txAmount tx) | tx <- onlyType Expense txs ]

-- | Each category's total together with its share of all expenses.
categoryShares :: [Transaction] -> [(Category, Money, Integer)]
categoryShares txs =
  [ (c, m, fromMaybe 0 (percentage m total)) | (c, m) <- categorySummary txs ]
  where
    total = totalExpenses txs

-- | The category with the highest spending, if there is any spending.
--
-- FUNCTION COMPOSITION + MAYBE: 'categorySummary' is already sorted
-- largest first, and 'listToMaybe' safely takes the first element
-- ('Nothing' for an empty list, where 'head' would crash).
highestSpendingCategory :: [Transaction] -> Maybe (Category, Money)
highestSpendingCategory = listToMaybe . categorySummary

-- | The single biggest expense.
largestExpense :: [Transaction] -> Maybe Transaction
largestExpense = listToMaybe . topByAmount 1 . onlyType Expense

------------------------------------------------------------------------
-- Months
------------------------------------------------------------------------

-- | Income, expenses, balance and savings rate of one month.
summariseMonth :: YearMonth -> [Transaction] -> MonthSummary
summariseMonth ym txs = MonthSummary
  { msMonth      = ym
  , msIncome     = inc
  , msExpenses   = ex
  , msBalance    = subtractMoney inc ex
  , msSavingsPct = savingsRate inc ex
  }
  where
    monthTxs = inMonth ym txs
    inc      = totalIncome monthTxs
    ex       = totalExpenses monthTxs

-- | One summary for every month that has data, oldest first.
-- LIST COMPREHENSION over the months present.
monthlySummaries :: [Transaction] -> [MonthSummary]
monthlySummaries txs = [ summariseMonth ym txs | ym <- monthsPresent txs ]

-- | The @n@ months ending with @ym@, oldest first.
--
-- LAZY EVALUATION: 'iterate prevMonth ym' is the INFINITE list
--   [ym, month before, month before that, ...]
-- 'take n' asks for only n of them, so only n are ever computed.
--
-- >>> lastNMonths 3 (YearMonth 2026 1)
-- the months Nov 2025, Dec 2025, Jan 2026 (in that order)
lastNMonths :: Int -> YearMonth -> [YearMonth]
lastNMonths n ym = reverse (take n (iterate prevMonth ym))

-- | Spending in one category for each of the given months.
categorySpendingByMonth :: Category -> [YearMonth] -> [Transaction] -> [(YearMonth, Money)]
categorySpendingByMonth c months txs =
  [ (ym, sumBy (\tx -> txCategory tx == c && toYearMonth (txDate tx) == ym) expenses)
  | ym <- months ]
  where
    expenses = onlyType Expense txs

-- | Percentage change from @old@ to @new@, rounded down.
-- 'Nothing' when @old@ is zero.
--
-- >>> percentChange (fromRupees 1000) (fromRupees 1250)
-- Just 25
percentChange :: Money -> Money -> Maybe Integer
percentChange old new = percentage (subtractMoney new old) old

-- | Average of a list of amounts; 'Nothing' for an empty list.
averageMoney :: [Money] -> Maybe Money
averageMoney ms = divideMoney (sumMoney ms) (length ms)

-- | Category-by-category comparison of two months. Categories with no
-- spending in either month are left out.
compareMonths :: YearMonth -> YearMonth -> [Transaction] -> [CategoryComparison]
compareMonths first second txs =
  [ CategoryComparison c a b (percentChange a b)
  | c <- categoriesFor Expense
  , let a = spentIn first c
  , let b = spentIn second c
  , isPositive a || isPositive b
  ]
  where
    spentIn ym c = sumBy (\tx -> txCategory tx == c && toYearMonth (txDate tx) == ym)
                         (onlyType Expense txs)

------------------------------------------------------------------------
-- Over time
------------------------------------------------------------------------

-- | The balance after each transaction, in date order.
--
-- EXPLICIT RECURSION WITH AN ACCUMULATOR: 'go' carries the balance so
-- far. Base case: no transactions left -> empty list. Recursive case:
-- compute the new balance, emit it, and recurse on the rest with the
-- new balance.
--
-- (This is exactly what the library function 'scanl' does; writing it
-- by hand shows how such functions work.)
--
-- Because the result is built lazily, @take 3 (runningBalance txs)@
-- only computes the first three balances.
runningBalance :: [Transaction] -> [(Transaction, Money)]
runningBalance = go zeroMoney . sortByDate
  where
    go :: Money -> [Transaction] -> [(Transaction, Money)]
    go _   []         = []
    go acc (tx : rest) =
      let acc' = acc <> signedAmount tx
      in  (tx, acc') : go acc' rest

------------------------------------------------------------------------
-- Dashboard
------------------------------------------------------------------------

-- | Everything the dashboard needs, computed in one place.
-- Works for ANY list — all transactions, or just one month's.
financialSummary :: [Transaction] -> FinancialSummary
financialSummary txs = FinancialSummary
  { fsIncome         = totalIncome txs
  , fsExpenses       = totalExpenses txs
  , fsBalance        = balance txs
  , fsSavingsPct     = savingsPercentage txs
  , fsTxCount        = length txs
  , fsTopCategory    = highestSpendingCategory txs
  , fsLargestExpense = largestExpense txs
  }
