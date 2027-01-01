-- |
-- Module      : Render
-- Description : Pure text formatting: tables, bars, menus and messages.
--
-- Every function here returns a 'String'; none of them prints anything.
-- Printing is done by Main/UI. Keeping presentation pure means the SAME
-- functions build both the screen output and the exported report file,
-- and they can be tested without running the program.
module Render
  ( -- * Layout helpers
    fit
  , padLeft
  , rule
  , heading
  , wrapText
  , bar
  , showPct
  , showChange
    -- * Screens
  , menuText
  , renderTransactions
  , renderSummary
  , renderBudgetReport
  , renderCategoryShares
  , renderMonthSummaries
  , renderComparison
  , renderInsights
  ) where

import Data.List (intercalate, isSuffixOf)

import Money
import Types
import Analytics (signedAmount, totalIncome, totalExpenses)
import Budget    (describeStatus, isAlert)
import Insights  (describeInsight)

------------------------------------------------------------------------
-- Layout helpers
------------------------------------------------------------------------

-- | Fit text into exactly @n@ columns: pad short text with spaces,
-- shorten long text and mark it with "..".
fit :: Int -> String -> String
fit n s
  | length s > n = take (n - 2) s ++ ".."
  | otherwise    = s ++ replicate (n - length s) ' '

-- | Right-align text in @n@ columns (used for amounts).
padLeft :: Int -> String -> String
padLeft n s = replicate (n - length s) ' ' ++ s

-- | A horizontal line.
rule :: Int -> String
rule n = "  " ++ replicate n '-'

-- | A boxed section title.
heading :: String -> String
heading title = unlines [line, "  " ++ title, line]
  where
    line = replicate 72 '='

-- | Word-wrap text to a maximum width.
--
-- RECURSION: 'go' takes as many words as fit on one line, emits that
-- line, and recurses on the remaining words. A single word longer than
-- the width is put on its own line rather than cut. 'keepAmounts' first
-- glues "Rs." to the number after it so an amount is never split.
wrapText :: Int -> String -> [String]
wrapText width = go . keepAmounts . words
  where
    keepAmounts (a : b : rest)
      | "Rs." `isSuffixOf` a = keepAmounts ((a ++ " " ++ b) : rest)
    keepAmounts (a : rest)   = a : keepAmounts rest
    keepAmounts []           = []

    go [] = []
    go ws = let (line, rest) = takeLine 0 ws
            in  unwords line : go rest

    takeLine :: Int -> [String] -> ([String], [String])
    takeLine _ [] = ([], [])
    takeLine used (w : ws)
      | used == 0 || used + 1 + length w <= width =
          let used'       = if used == 0 then length w else used + 1 + length w
              (more, rest) = takeLine used' ws
          in  (w : more, rest)
      | otherwise = ([], w : ws)

-- | A text progress bar, e.g.  bar 10 70  ==  "[#######...]"
-- Percentages above 100 show a full bar.
bar :: Int -> Integer -> String
bar width pct = "[" ++ replicate filled '#' ++ replicate (width - filled) '.' ++ "]"
  where
    clamped = max 0 (min 100 pct)
    filled  = fromIntegral clamped * width `div` 100

showPct :: Integer -> String
showPct p = show p ++ "%"

-- | Show a percentage change with its sign; 'Nothing' means the old value
-- was zero, so the spending is "new".
showChange :: Maybe Integer -> String
showChange Nothing = "new"
showChange (Just p)
  | p > 0     = "+" ++ show p ++ "%"
  | otherwise = show p ++ "%"

------------------------------------------------------------------------
-- Main menu
------------------------------------------------------------------------

menuText :: String
menuText = unlines
  [ ""
  , replicate 72 '='
  , "                        SMART EXPENSE TRACKER"
  , replicate 72 '='
  , "   1. Add Transaction                 7. Category-wise Analytics"
  , "   2. View Transactions               8. Monthly Spending Comparison"
  , "   3. Search Transactions             9. Smart Spending Insights"
  , "   4. Delete Transaction             10. Export Financial Report"
  , "   5. Manage Monthly Budget          11. Exit"
  , "   6. View Financial Dashboard"
  , replicate 72 '='
  ]

------------------------------------------------------------------------
-- Transactions table
------------------------------------------------------------------------

-- | A table of transactions with a totals line.
-- PATTERN MATCHING handles the empty list separately.
renderTransactions :: [Transaction] -> String
renderTransactions []  = "  (no transactions to show)\n"
renderTransactions txs = unlines $
     [ header, rule 92 ]
  ++ map row txs
  ++ [ rule 92
     , "  " ++ show (length txs) ++ " transaction(s)   Income: " ++ formatMoney (totalIncome txs)
         ++ "   Expenses: " ++ formatMoney (totalExpenses txs)
     ]
  where
    header = "  " ++ padLeft 4 "ID" ++ "  " ++ fit 10 "Date" ++ "  " ++ fit 7 "Type"
             ++ "  " ++ fit 13 "Category" ++ "  " ++ padLeft 17 "Amount" ++ "  " ++ "Description"
    row tx = "  " ++ padLeft 4 (show (txId tx))
             ++ "  " ++ fit 10 (formatDate (txDate tx))
             ++ "  " ++ fit 7 (show (txType tx))
             ++ "  " ++ fit 13 (show (txCategory tx))
             ++ "  " ++ padLeft 17 (formatMoney (signedAmount tx))
             ++ "  " ++ fit 30 (txDescription tx)

------------------------------------------------------------------------
-- Dashboard summary
------------------------------------------------------------------------

-- | The key figures of a 'FinancialSummary'. Each 'Maybe' field gets a
-- sensible message when it is 'Nothing' ('maybe' handles both cases).
renderSummary :: String -> FinancialSummary -> String
renderSummary title fs = unlines
  [ "  " ++ title
  , rule 50
  , "  Total income      : " ++ padLeft 18 (formatMoney (fsIncome fs))
  , "  Total expenses    : " ++ padLeft 18 (formatMoney (fsExpenses fs))
  , "  Available balance : " ++ padLeft 18 (formatMoney (fsBalance fs))
  , "  Savings rate      : " ++ maybe "n/a (no income recorded)" showPct (fsSavingsPct fs)
  , "  Transactions      : " ++ show (fsTxCount fs)
  , "  Highest spending  : " ++ maybe "n/a (no expenses)"
                                     (\(c, m) -> show c ++ " (" ++ formatMoney m ++ ")")
                                     (fsTopCategory fs)
  , "  Largest expense   : " ++ maybe "n/a"
                                     (\t -> formatMoney (txAmount t) ++ " - " ++ txDescription t
                                            ++ " (" ++ formatDate (txDate t) ++ ")")
                                     (fsLargestExpense fs)
  ]

------------------------------------------------------------------------
-- Budget report
------------------------------------------------------------------------

-- | Budget table for one month, followed by any warnings and alerts.
renderBudgetReport :: YearMonth -> [BudgetLine] -> String
renderBudgetReport ym []    = "  No budgets or expenses recorded for " ++ formatYearMonth ym ++ ".\n"
renderBudgetReport ym lns   = unlines $
     [ "  Budget status for " ++ formatYearMonth ym
     , rule 96
     , "  " ++ fit 13 "Category" ++ padLeft 17 "Limit" ++ padLeft 17 "Spent"
       ++ padLeft 17 "Remaining" ++ "  " ++ fit 6 "Used" ++ fit 14 "" ++ "Status"
     , rule 96
     ]
  ++ map row lns
  ++ [ rule 96 ]
  ++ alertLines
  where
    row l =
      let (remaining, used, label) = statusCells (blStatus l)
      in  "  " ++ fit 13 (show (blCategory l))
          ++ padLeft 17 (maybe "-" formatMoney (blLimit l))
          ++ padLeft 17 (formatMoney (blSpent l))
          ++ padLeft 17 remaining
          ++ "  " ++ fit 6 used ++ fit 14 (usageBar (blStatus l)) ++ label

    alerts = filter (isAlert . blStatus) lns
    alertLines
      | null alerts = [ "  No budget warnings for this month." ]
      | otherwise   = [ "  " ++ describeStatus (blCategory l) (blStatus l) | l <- alerts ]

-- | The cells shown for each kind of status (PATTERN MATCHING).
statusCells :: BudgetStatus -> (String, String, String)
statusCells NoBudgetSet            = ("-", "-", "no budget set")
statusCells (WithinBudget p left)  = (formatMoney left, showPct p, "OK")
statusCells (NearLimit p left)     = (formatMoney left, showPct p, "WARNING (80%+)")
statusCells (OverBudget p over)    = ("-" ++ formatMoney over, showPct p, "EXCEEDED")

usageBar :: BudgetStatus -> String
usageBar NoBudgetSet          = ""
usageBar (WithinBudget p _)   = bar 10 p
usageBar (NearLimit p _)      = bar 10 p
usageBar (OverBudget p _)     = bar 10 p

------------------------------------------------------------------------
-- Category analytics
------------------------------------------------------------------------

-- | Category totals with their share of expenses and a bar chart.
renderCategoryShares :: [(Category, Money, Integer)] -> String
renderCategoryShares []     = "  (no expenses in this period)\n"
renderCategoryShares shares = unlines $
     [ "  " ++ fit 13 "Category" ++ padLeft 17 "Spent" ++ padLeft 8 "Share" ++ "  Distribution"
     , rule 72 ]
  ++ [ "  " ++ fit 13 (show c) ++ padLeft 17 (formatMoney m) ++ padLeft 8 (showPct p)
       ++ "  " ++ bar 30 p
     | (c, m, p) <- shares ]
  ++ [ rule 72 ]

------------------------------------------------------------------------
-- Monthly figures
------------------------------------------------------------------------

renderMonthSummaries :: [MonthSummary] -> String
renderMonthSummaries []  = "  (no months with data yet)\n"
renderMonthSummaries mss = unlines $
     [ "  " ++ fit 10 "Month" ++ padLeft 18 "Income" ++ padLeft 18 "Expenses"
       ++ padLeft 18 "Balance" ++ padLeft 10 "Savings"
     , rule 74 ]
  ++ [ "  " ++ fit 10 (formatYearMonth (msMonth s))
       ++ padLeft 18 (formatMoney (msIncome s))
       ++ padLeft 18 (formatMoney (msExpenses s))
       ++ padLeft 18 (formatMoney (msBalance s))
       ++ padLeft 10 (maybe "n/a" showPct (msSavingsPct s))
     | s <- mss ]
  ++ [ rule 74 ]

-- | Side-by-side comparison; the two column titles are parameters so the
-- same function shows "Oct 2026 vs Nov 2026" and "3-month avg vs now".
renderComparison :: String -> String -> [CategoryComparison] -> String
renderComparison _ _ [] = "  (nothing to compare)\n"
renderComparison firstTitle secondTitle ccs = unlines $
     [ "  " ++ fit 13 "Category" ++ padLeft 18 firstTitle ++ padLeft 18 secondTitle
       ++ padLeft 10 "Change"
     , rule 61 ]
  ++ [ "  " ++ fit 13 (show (ccCategory c))
       ++ padLeft 18 (formatMoney (ccFirst c))
       ++ padLeft 18 (formatMoney (ccSecond c))
       ++ padLeft 10 (showChange (ccChangePct c))
     | c <- ccs ]
  ++ [ rule 61 ]

------------------------------------------------------------------------
-- Insights
------------------------------------------------------------------------

-- | Numbered, word-wrapped insights.
renderInsights :: YearMonth -> [Insight] -> String
renderInsights ym []  = "  No insights for " ++ formatYearMonth ym ++ " - spending looks steady.\n"
renderInsights ym ins = unlines $
  ("  Insights for " ++ formatYearMonth ym ++ " (" ++ show (length ins) ++ " found)") :
  "" :
  intercalate [""] [ numbered n (describeInsight i) | (n, i) <- zip [1 :: Int ..] ins ]
  where
    numbered n text = case wrapText 64 text of
      []            -> []
      (first : more) -> (padLeft 5 (show n ++ ".") ++ " " ++ first)
                        : map ("      " ++) more
