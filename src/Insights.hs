-- |
-- Module      : Insights
-- Description : Rule-based "smart" spending insights.
--
-- No machine learning and no external services: every insight comes
-- from a simple, transparent rule that can be explained in one sentence
-- and checked by hand. All thresholds are named constants below, so the
-- rules are easy to find and change.
--
--   RULE 1  Savings:     compare this month's savings rate with 20%
--                        (the "50/30/20" budgeting guideline).
--   RULE 2  Unusual:     an expense is unusual if it is at least 2x the
--                        average of the OTHER expenses in its category
--                        (needs at least 3 others to compare with).
--   RULE 3  Increase:    a category is flagged if this month's spending
--                        is more than 20% above its average over the
--                        previous 3 months (and at least Rs. 500).
--   RULE 4  Reduce:      a discretionary category (Food, Entertainment,
--                        Shopping) taking 25% or more of the month's
--                        expenses is a candidate for cutting back.
--   RULE 5  Frequent:    5 or more purchases in one category in a month
--                        is reported as a spending pattern.
--   RULE 6  Budget:      a category with recent spending but no budget
--                        gets a suggested limit = its recent monthly
--                        average rounded up to the next Rs. 500.
--
-- "This month" is passed in as an argument; the program uses the latest
-- month present in the data, so the functions stay pure.
module Insights
  ( -- * Generating insights
    generateInsights
  , latestInsights
    -- * Individual rules
  , savingsInsight
  , unusualTransactions
  , spendingIncreases
  , reductionCandidates
  , frequentSpending
  , budgetSuggestions
    -- * Historical comparison table
  , historicalComparison
  , historyMonths
    -- * Presentation
  , describeInsight
  , insightPriority
    -- * Rule thresholds
  , savingsTarget
  , unusualMultiplier
  , minComparisons
  , increaseThreshold
  , shareThreshold
  , frequentThreshold
  ) where

import Control.Monad (guard)
import Data.List     (sortOn)
import Data.Maybe    (isNothing, mapMaybe)

import Money
import Types
import Transactions (inMonth, onlyType, monthsPresent, latestMonth)
import Analytics    (totalIncome, totalExpenses, categoryShares, averageMoney,
                     percentChange, lastNMonths, savingsRate)
import Budget       (spentInCategory, findBudget)

------------------------------------------------------------------------
-- Rule thresholds
------------------------------------------------------------------------

savingsTarget      :: Integer
savingsTarget      = 20            -- percent of income

unusualMultiplier  :: Integer
unusualMultiplier  = 2             -- "at least 2x the typical amount"

minComparisons     :: Int
minComparisons     = 3             -- transactions needed to judge "typical"

increaseThreshold  :: Integer
increaseThreshold  = 20            -- percent above the historical average

minIncreaseAmount  :: Money
minIncreaseAmount  = fromRupees 500

shareThreshold     :: Integer
shareThreshold     = 25            -- percent of the month's expenses

frequentThreshold  :: Int
frequentThreshold  = 5             -- purchases per month

historyMonths      :: Int
historyMonths      = 3             -- months used for averages

budgetRounding     :: Money
budgetRounding     = fromRupees 500

------------------------------------------------------------------------
-- Putting the rules together
------------------------------------------------------------------------

-- | All insights for a given month, most important first.
--
-- Each rule is an independent pure function returning a list; 'concat'
-- joins them and 'sortOn' orders them by priority. A new rule can be
-- added by writing one function and adding it to this list.
generateInsights :: YearMonth -> [Budget] -> [Transaction] -> [Insight]
generateInsights ym budgets txs =
  sortOn insightPriority $ concat
    [ savingsInsight      ym txs
    , unusualTransactions ym txs
    , spendingIncreases   ym txs
    , reductionCandidates ym txs
    , frequentSpending    ym txs
    , budgetSuggestions   ym budgets txs
    ]

-- | Insights for the latest month in the data ('Nothing' if there is
-- no data at all).
latestInsights :: [Budget] -> [Transaction] -> Maybe (YearMonth, [Insight])
latestInsights budgets txs =
  fmap (\ym -> (ym, generateInsights ym budgets txs)) (latestMonth txs)

-- | Lower number = shown first. Pattern matching with wildcards.
insightPriority :: Insight -> Int
insightPriority SavingsAdvice{}      = 1
insightPriority UnusualTransaction{} = 2
insightPriority SpendingIncrease{}   = 3
insightPriority ReduceSpending{}     = 4
insightPriority FrequentSpending{}   = 5
insightPriority BudgetSuggestion{}   = 6

------------------------------------------------------------------------
-- RULE 1: savings rate
------------------------------------------------------------------------

-- | Savings rate of the month and, if it is below target, how much more
-- would have had to be saved to reach it. Empty when there is no income.
savingsInsight :: YearMonth -> [Transaction] -> [Insight]
savingsInsight ym txs = case savingsRate income expenses of
  Nothing  -> []
  Just pct -> [SavingsAdvice pct shortfall]
  where
    monthTxs  = inMonth ym txs
    income    = totalIncome monthTxs
    expenses  = totalExpenses monthTxs
    saved     = subtractMoney income expenses
    target    = percentOf savingsTarget income
    shortfall = if saved < target then subtractMoney target saved else zeroMoney

------------------------------------------------------------------------
-- RULE 2: unusually large transactions
------------------------------------------------------------------------

-- | Expenses of the month that are unusually large for their category.
-- 'mapMaybe' applies 'checkUnusual' to every expense and keeps only the
-- 'Just' results.
unusualTransactions :: YearMonth -> [Transaction] -> [Insight]
unusualTransactions ym txs = mapMaybe (checkUnusual allExpenses) (inMonth ym allExpenses)
  where
    allExpenses = onlyType Expense txs

-- | THE MAYBE MONAD: every line may "fail" (produce Nothing), and the
-- first failure makes the whole result Nothing — just like the Either
-- monad in Validation, but without an error message.
--
-- 'guard' fails (gives Nothing) when its condition is False.
checkUnusual :: [Transaction] -> Transaction -> Maybe Insight
checkUnusual allExpenses tx = do
  let others = [ o | o <- allExpenses
                   , txCategory o == txCategory tx
                   , txId o /= txId tx ]
  guard (length others >= minComparisons)            -- enough history?
  typical <- averageMoney (map txAmount others)       -- Nothing if empty
  guard (txAmount tx >= scaleMoney unusualMultiplier typical)
  pure (UnusualTransaction tx typical)

------------------------------------------------------------------------
-- RULE 3: spending increases compared with history
------------------------------------------------------------------------

-- | The previous months (up to 3) that actually have data.
-- Months before the user started recording are not counted as zero.
previousMonths :: YearMonth -> [Transaction] -> [YearMonth]
previousMonths ym txs =
  [ m | m <- lastNMonths historyMonths (prevMonth ym), m `elem` present ]
  where
    present = monthsPresent txs

-- | Average monthly spending of a category over some months.
averageSpending :: [YearMonth] -> Category -> [Transaction] -> Maybe Money
averageSpending months c txs = averageMoney [ spentInCategory m c txs | m <- months ]

-- | Categories whose spending this month is well above their history.
spendingIncreases :: YearMonth -> [Transaction] -> [Insight]
spendingIncreases ym txs = mapMaybe check (categoriesFor Expense)
  where
    history = previousMonths ym txs
    check c = do                                       -- Maybe monad again
      avg <- averageSpending history c txs              -- Nothing: no history
      let now = spentInCategory ym c txs
      pct <- percentChange avg now                      -- Nothing: avg was 0
      guard (pct > increaseThreshold && now >= minIncreaseAmount)
      pure (SpendingIncrease c now avg pct)

-- | For every expense category: (historical average, this month, change).
-- Reuses 'CategoryComparison' from the Analytics phase, with "first" =
-- the historical average and "second" = this month.
historicalComparison :: YearMonth -> [Transaction] -> [CategoryComparison]
historicalComparison ym txs =
  [ CategoryComparison c avg now (percentChange avg now)
  | c <- categoriesFor Expense
  , Just avg <- [averageSpending history c txs]   -- pattern in a comprehension:
                                                  -- Nothing is simply skipped
  , let now = spentInCategory ym c txs
  , isPositive avg || isPositive now
  ]
  where
    history = previousMonths ym txs

------------------------------------------------------------------------
-- RULE 4: categories where spending can be reduced
------------------------------------------------------------------------

-- | Discretionary categories with a large share of the month's expenses.
reductionCandidates :: YearMonth -> [Transaction] -> [Insight]
reductionCandidates ym txs =
  [ ReduceSpending c spent share
  | (c, spent, share) <- categoryShares (inMonth ym txs)
  , isDiscretionary c
  , share >= shareThreshold
  ]

------------------------------------------------------------------------
-- RULE 5: spending patterns (frequent purchases)
------------------------------------------------------------------------

-- | Categories with many purchases this month, and the average size.
frequentSpending :: YearMonth -> [Transaction] -> [Insight]
frequentSpending ym txs =
  [ FrequentSpending c count avg
  | c <- categoriesFor Expense
  , let amounts = [ txAmount t | t <- monthExpenses, txCategory t == c ]
  , let count   = length amounts
  , count >= frequentThreshold
  , Just avg <- [averageMoney amounts]
  ]
  where
    monthExpenses = onlyType Expense (inMonth ym txs)

------------------------------------------------------------------------
-- RULE 6: budget recommendations
------------------------------------------------------------------------

-- | Suggested limits for categories that have spending but no budget.
-- The average covers this month and the previous months with data.
budgetSuggestions :: YearMonth -> [Budget] -> [Transaction] -> [Insight]
budgetSuggestions ym budgets txs =
  [ BudgetSuggestion c (roundUpTo budgetRounding avg)
  | c <- categoriesFor Expense
  , isNothing (findBudget ym c budgets)
  , Just avg <- [averageSpending recent c txs]
  , isPositive avg
  ]
  where
    recent = previousMonths ym txs ++ [ym]

------------------------------------------------------------------------
-- Presentation
------------------------------------------------------------------------

-- | A clear explanation of each insight, including the rule's numbers.
-- PATTERN MATCHING + GUARDS: the savings message depends on the rate.
describeInsight :: Insight -> String
describeInsight (SavingsAdvice pct shortfall)
  | pct < 0              = "[SAVINGS] You spent more than you earned this month (savings rate "
                           ++ show pct ++ "%). Review your largest expenses first."
  | pct < savingsTarget  = "[SAVINGS] You saved " ++ show pct ++ "% of your income, below the "
                           ++ show savingsTarget ++ "% target. Saving another "
                           ++ formatMoney shortfall ++ " would reach it."
  | otherwise            = "[SAVINGS] Well done: you saved " ++ show pct
                           ++ "% of your income (target " ++ show savingsTarget ++ "%)."
describeInsight (UnusualTransaction tx typical) =
  "[UNUSUAL] " ++ formatMoney (txAmount tx) ++ " on " ++ formatDate (txDate tx)
    ++ " for '" ++ txDescription tx ++ "' (" ++ show (txCategory tx)
    ++ ") is more than " ++ show unusualMultiplier ++ "x your typical "
    ++ show (txCategory tx) ++ " expense of " ++ formatMoney typical ++ "."
describeInsight (SpendingIncrease c now avg pct) =
  "[TREND] " ++ show c ++ " spending is " ++ formatMoney now ++ ", which is "
    ++ show pct ++ "% above your " ++ show historyMonths ++ "-month average of "
    ++ formatMoney avg ++ "."
describeInsight (ReduceSpending c spent share) =
  "[REDUCE] " ++ show c ++ " takes " ++ show share ++ "% of this month's expenses ("
    ++ formatMoney spent ++ "). Cutting it by 20% would save "
    ++ formatMoney (percentOf 20 spent) ++ " a month."
describeInsight (FrequentSpending c count avg) =
  "[PATTERN] You made " ++ show count ++ " " ++ show c
    ++ " purchases this month, averaging " ++ formatMoney avg ++ " each."
describeInsight (BudgetSuggestion c limit) =
  "[BUDGET] No budget is set for " ++ show c ++ ". Based on your recent spending, "
    ++ "a limit of " ++ formatMoney limit ++ " per month is suggested."
