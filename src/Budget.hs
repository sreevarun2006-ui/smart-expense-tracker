-- |
-- Module      : Budget
-- Description : Monthly category budgets, remaining amounts and alerts.
--
-- All functions are pure. They take the budgets and transactions as
-- arguments and return new values; nothing is stored or modified here.
--
-- Alert rules (from the project requirements):
--   * spending  < 80% of the limit  -> WithinBudget
--   * spending >= 80% of the limit  -> NearLimit   (warning)
--   * spending  > 100% of the limit -> OverBudget  (alert)
module Budget
  ( -- * Looking up and changing budgets
    findBudget
  , budgetsForMonth
  , setBudget
  , removeBudget
  , copyBudgets
    -- * Spending against budgets
  , spentInCategory
  , classifyUsage
  , budgetStatus
  , budgetReport
  , budgetAlerts
  , checkNewExpense
  , totalBudgeted
    -- * Describing results
  , isAlert
  , describeStatus
  , warningThreshold
  ) where

import Data.List  (find, sortOn)
import Data.Maybe (isJust)

import Money
import Types
import Transactions (applyFilter)

-- | The percentage at which a warning is raised. Defined once, so the
-- rule can be changed in exactly one place.
warningThreshold :: Integer
warningThreshold = 80

------------------------------------------------------------------------
-- Looking up and changing budgets
------------------------------------------------------------------------

-- | Is a budget the one for this month and category?
sameSlot :: YearMonth -> Category -> Budget -> Bool
sameSlot ym c b = budgetMonth b == ym && budgetCategory b == c

-- | The budget for one category in one month, if it has been set.
-- 'Maybe' expresses "there might not be one" without using null.
findBudget :: YearMonth -> Category -> [Budget] -> Maybe Budget
findBudget ym c = find (sameSlot ym c)

-- | All budgets of one month, in category order.
budgetsForMonth :: YearMonth -> [Budget] -> [Budget]
budgetsForMonth ym = sortOn budgetCategory . filter ((== ym) . budgetMonth)

-- | Set (add or replace) a budget.
--
-- IMMUTABILITY: we build a new list that keeps every OTHER budget and
-- adds the new one. If a budget already existed for that month and
-- category it is simply left out of the new list, i.e. replaced.
setBudget :: Budget -> [Budget] -> [Budget]
setBudget new budgets =
  new : filter (not . sameSlot (budgetMonth new) (budgetCategory new)) budgets

-- | Remove a budget. 'Either' reports the case where none existed.
removeBudget :: YearMonth -> Category -> [Budget] -> Either String [Budget]
removeBudget ym c budgets
  | any (sameSlot ym c) budgets = Right (filter (not . sameSlot ym c) budgets)
  | otherwise = Left ("No " ++ show c ++ " budget exists for " ++ formatYearMonth ym)

-- | Copy every budget of month @from@ into month @to@, replacing any
-- budgets already set for @to@. Handy at the start of a new month.
--
-- RECORD UPDATE SYNTAX: @b { budgetMonth = to }@ does not change @b@;
-- it creates a COPY of @b@ with one field different.
--
-- 'foldr' applies 'setBudget' once per copied budget, threading the
-- growing list through each step.
copyBudgets :: YearMonth -> YearMonth -> [Budget] -> Either String [Budget]
copyBudgets from to budgets =
  case budgetsForMonth from budgets of
    []     -> Left ("No budgets found for " ++ formatYearMonth from)
    source -> Right (foldr setBudget budgets [ b { budgetMonth = to } | b <- source ])

------------------------------------------------------------------------
-- Spending against budgets
------------------------------------------------------------------------

-- | Total EXPENSE amount for one category in one month.
--
-- FUNCTION COMPOSITION, read right to left:
--   1. keep matching transactions   (applyFilter)
--   2. take their amounts           (map txAmount)
--   3. add them up                  (sumMoney)
spentInCategory :: YearMonth -> Category -> [Transaction] -> Money
spentInCategory ym c =
  sumMoney . map txAmount . applyFilter (AllOf [ByType Expense, ByMonth ym, ByCategory c])

-- | Classify spending against a limit. GUARDS express the business
-- rules in the same order a person would read them.
--
-- >>> classifyUsage (fromRupees 500) (fromRupees 1000)
-- WithinBudget 50 (Money 50000)
-- >>> classifyUsage (fromRupees 850) (fromRupees 1000)
-- NearLimit 85 (Money 15000)
-- >>> classifyUsage (fromRupees 1200) (fromRupees 1000)
-- OverBudget 120 (Money 20000)
classifyUsage :: Money -> Money -> BudgetStatus
classifyUsage spent limit =
  case percentage spent limit of
    Nothing -> NoBudgetSet               -- a zero limit is not a real budget
    Just pct
      | spent > limit           -> OverBudget   pct (subtractMoney spent limit)
      | pct >= warningThreshold -> NearLimit    pct (subtractMoney limit spent)
      | otherwise               -> WithinBudget pct (subtractMoney limit spent)

-- | Status of one category in one month.
--
-- 'maybe' is a higher-order function that handles both cases of a
-- 'Maybe':  maybe <value if Nothing> <function if Just> <the Maybe>
budgetStatus :: YearMonth -> Category -> [Budget] -> [Transaction] -> BudgetStatus
budgetStatus ym c budgets txs =
  maybe NoBudgetSet
        (\b -> classifyUsage (spentInCategory ym c txs) (budgetLimit b))
        (findBudget ym c budgets)

-- | One report row for every expense category that has a budget OR has
-- spending in that month. Categories with neither are left out.
--
-- LIST COMPREHENSION with local definitions ('let') and a condition.
budgetReport :: YearMonth -> [Budget] -> [Transaction] -> [BudgetLine]
budgetReport ym budgets txs =
  [ BudgetLine c limit spent (budgetStatus ym c budgets txs)
  | c <- categoriesFor Expense
  , let limit = fmap budgetLimit (findBudget ym c budgets)
  , let spent = spentInCategory ym c txs
  , isJust limit || isPositive spent
  ]

-- | Only the lines that need the user's attention.
budgetAlerts :: YearMonth -> [Budget] -> [Transaction] -> [BudgetLine]
budgetAlerts ym budgets txs = filter (isAlert . blStatus) (budgetReport ym budgets txs)

-- | Called right after a transaction is added: if it is an expense that
-- pushes its category to 80% or beyond, return a warning message.
--
-- PATTERN MATCHING on the transaction type: income never triggers a
-- budget warning.
checkNewExpense :: Transaction -> [Budget] -> [Transaction] -> Maybe String
checkNewExpense tx budgets txs = case txType tx of
  Income  -> Nothing
  Expense
    | isAlert status -> Just (describeStatus (txCategory tx) status)
    | otherwise      -> Nothing
  where
    status = budgetStatus (toYearMonth (txDate tx)) (txCategory tx) budgets txs

-- | Sum of all limits set for a month.
totalBudgeted :: YearMonth -> [Budget] -> Money
totalBudgeted ym = sumMoney . map budgetLimit . budgetsForMonth ym

------------------------------------------------------------------------
-- Describing results
------------------------------------------------------------------------

-- | Does this status need a warning or alert? Pattern matching.
isAlert :: BudgetStatus -> Bool
isAlert (NearLimit _ _)  = True
isAlert (OverBudget _ _) = True
isAlert _                = False

-- | A human-readable message for every possible status.
-- PATTERN MATCHING extracts the data carried by each constructor;
-- -Wall would warn us if a constructor were forgotten.
describeStatus :: Category -> BudgetStatus -> String
describeStatus c NoBudgetSet =
  show c ++ ": no budget set"
describeStatus c (WithinBudget pct left) =
  show c ++ ": OK - " ++ show pct ++ "% used, " ++ formatMoney left ++ " remaining"
describeStatus c (NearLimit pct left) =
  "WARNING - " ++ show c ++ ": " ++ show pct ++ "% of budget used, only "
    ++ formatMoney left ++ " remaining"
describeStatus c (OverBudget pct over) =
  "ALERT - " ++ show c ++ ": budget exceeded by " ++ formatMoney over
    ++ " (" ++ show pct ++ "% used)"
