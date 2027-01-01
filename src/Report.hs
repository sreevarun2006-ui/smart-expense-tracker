-- |
-- Module      : Report
-- Description : Builds the exportable financial report as pure text.
--
-- 'buildReport' is a PURE function: it only assembles a String from the
-- pure Analytics, Budget, Insights and Render functions. Writing the
-- String to a file is done separately (Storage.saveTextFile), so the
-- report can be tested without touching the disk.
module Report
  ( buildReport
  , reportFileName
  ) where

import Types
import Transactions (inMonth, sortByDate)
import Analytics    (financialSummary, categoryShares, monthlySummaries)
import Budget       (budgetReport)
import Insights     (generateInsights, historicalComparison)
import Render

-- | The file name used for a month's report, e.g. "report-11-2026.txt".
reportFileName :: YearMonth -> FilePath
reportFileName ym = "report-" ++ formatMonthCode ym ++ ".txt"

-- | The complete report for one month.
--
-- 'concat' over a list of sections: each section is an independent
-- pure computation, so adding or removing a section is a one-line
-- change.
buildReport :: YearMonth -> AppState -> String
buildReport ym st = concat
  [ heading ("SMART EXPENSE TRACKER - FINANCIAL REPORT: " ++ formatYearMonth ym)
  , "\n"
  , renderSummary ("SUMMARY FOR " ++ formatYearMonth ym) (financialSummary monthTxs)
  , "\n"
  , renderSummary "ALL-TIME SUMMARY" (financialSummary txs)
  , "\n" ++ heading "BUDGETS"
  , renderBudgetReport ym (budgetReport ym (stBudgets st) txs)
  , "\n" ++ heading "SPENDING BY CATEGORY"
  , renderCategoryShares (categoryShares monthTxs)
  , "\n" ++ heading "MONTH-BY-MONTH OVERVIEW"
  , renderMonthSummaries (monthlySummaries txs)
  , "\n" ++ heading "THIS MONTH COMPARED WITH THE PREVIOUS 3 MONTHS"
  , renderComparison "3-month avg" (formatYearMonth ym) (historicalComparison ym txs)
  , "\n" ++ heading "SMART INSIGHTS"
  , renderInsights ym (generateInsights ym (stBudgets st) txs)
  , "\n" ++ heading ("TRANSACTIONS IN " ++ formatYearMonth ym)
  , renderTransactions (sortByDate monthTxs)
  , "\n  End of report.\n"
  ]
  where
    txs      = stTransactions st
    monthTxs = inMonth ym txs
