-- |
-- Module      : Main
-- Description : Program entry point and the interactive menu.
--
-- This is the IMPERATIVE SHELL around the functional core. It does only
-- three things:
--   1. read input       (UI helpers),
--   2. call pure functions from the core modules,
--   3. print results and save files.
--
-- STATE WITHOUT MUTATION: there are no mutable variables. The current
-- 'AppState' is an argument of 'mainLoop'. Each menu action receives the
-- state and RETURNS a (possibly new) state, and 'mainLoop' calls itself
-- with that value. The recursion IS the loop.
module Main (main) where

import Control.Applicative ((<|>))
import Control.Monad       (forM_, unless)
import System.IO

import Money
import Types
import Validation
import Transactions
import Budget
import Analytics
import Insights
import Storage
import Render
import Report
import UI

------------------------------------------------------------------------
-- Start-up
------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  hSetEncoding stdout utf8
  putStr (heading "SMART EXPENSE TRACKER - loading data")
  txResult     <- loadTransactions transactionsFile
  budgetResult <- loadBudgets budgetsFile
  forM_ (warnings txResult ++ warnings budgetResult) showWarning
  let state = AppState { stTransactions = loaded txResult
                       , stBudgets      = loaded budgetResult }
  showSuccess ("Loaded " ++ show (length (stTransactions state)) ++ " transactions and "
               ++ show (length (stBudgets state)) ++ " budgets.")
  mainLoop state

-- | The program loop, written as RECURSION over the application state.
mainLoop :: AppState -> IO ()
mainLoop state = do
  putStr menuText
  choice <- askValid "  Choose an option (1-11): " (parseMenuChoice 1 11)
  if choice == 11
    then putStrLn "\n  Goodbye! Your data is saved in the data/ folder.\n"
    else do
      newState <- runAction choice state
      pause
      mainLoop newState

-- | Dispatch a menu choice. PATTERN MATCHING on the option number.
-- Each action has type  AppState -> IO AppState.
runAction :: Int -> AppState -> IO AppState
runAction 1  = addTransactionFlow
runAction 2  = readOnly viewTransactions
runAction 3  = readOnly searchFlow
runAction 4  = deleteFlow
runAction 5  = budgetMenu
runAction 6  = readOnly dashboard
runAction 7  = readOnly categoryAnalytics
runAction 8  = readOnly monthlyComparison
runAction 9  = readOnly smartInsights
runAction 10 = readOnly exportReport
runAction _  = pure              -- unreachable: the choice is validated

-- | Turn a display-only action into a state-returning one.
-- HIGHER-ORDER FUNCTION: it takes an action and returns a new action
-- that runs it and hands back the unchanged state.
readOnly :: (AppState -> IO ()) -> AppState -> IO AppState
readOnly action st = action st >> pure st

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

-- | "The current month": the latest month with transactions, otherwise
-- the latest month with a budget. '<|>' picks the first 'Just'.
currentMonth :: AppState -> Maybe YearMonth
currentMonth st = latestMonth (stTransactions st) <|> latestBudgetMonth
  where
    latestBudgetMonth = case map budgetMonth (stBudgets st) of
      []     -> Nothing
      months -> Just (maximum months)

-- | Report the outcome of a save. 'either' handles both cases of an Either.
reportSave :: Either String () -> IO ()
reportSave = either (\e -> showError (e ++ " (the change is kept in memory)")) pure

saveTxs :: AppState -> IO ()
saveTxs st = saveTransactions transactionsFile (stTransactions st) >>= reportSave

saveBs :: AppState -> IO ()
saveBs st = saveBudgets budgetsFile (stBudgets st) >>= reportSave

cancelled :: AppState -> IO AppState
cancelled st = say "  Cancelled - nothing was changed.\n" >> pure st

------------------------------------------------------------------------
-- 1. Add transaction
------------------------------------------------------------------------

-- | Every field is validated as soon as it is typed (askValid re-asks
-- on error). The category list offered depends on the type chosen, so
-- an Income cannot be filed under Food.
addTransactionFlow :: AppState -> IO AppState
addTransactionFlow st = do
  section "ADD TRANSACTION"
  mType <- askOptional "  Type - (I)ncome or (E)xpense [Enter = cancel]: " parseTxType
  case mType of
    Nothing -> cancelled st
    Just ty -> do
      date     <- askValid "  Date (DD-MM-YYYY): " parseDate
      amount   <- askValid "  Amount in rupees (e.g. 1250.50): " parseAmount
      category <- askCategory (categoriesFor ty)
      desc     <- askValid "  Description: " parseDescription
      let tx = Transaction
            { txId          = nextId (stTransactions st)
            , txDate        = date
            , txAmount      = amount
            , txType        = ty
            , txCategory    = category
            , txDescription = desc
            }
      say ("\n" ++ renderTransactions [tx])
      ok <- askYesNo "  Save this transaction? (y/n): "
      if not ok
        then cancelled st
        else do
          -- IMMUTABILITY: a new state is built; 'st' itself is unchanged.
          let st' = st { stTransactions = addTransaction tx (stTransactions st) }
          saveTxs st'
          showSuccess ("Transaction " ++ show (txId tx) ++ " saved.")
          -- 'forM_' over a Maybe runs the action only if it is 'Just'.
          forM_ (checkNewExpense tx (stBudgets st') (stTransactions st')) showWarning
          pure st'

------------------------------------------------------------------------
-- 2. View transactions
------------------------------------------------------------------------

viewTransactions :: AppState -> IO ()
viewTransactions st = do
  section "ALL TRANSACTIONS (newest first)"
  say (renderTransactions (latestFirst (stTransactions st)))

------------------------------------------------------------------------
-- 3. Search
------------------------------------------------------------------------

-- | Build a 'Filter' value from the user's choices, then apply it with
-- the pure 'applyFilter'. '<$>' (fmap) wraps the IO result in a
-- constructor without leaving IO.
searchFlow :: AppState -> IO ()
searchFlow st = do
  section "SEARCH TRANSACTIONS"
  say $ unlines
    [ "  1. By keyword (description or category)"
    , "  2. By category"
    , "  3. By month"
    , "  4. By type (income / expense)"
    , "  5. By amount range"
    , "  6. By category AND month"
    , "  7. Back" ]
  choice <- askValid "  Search option (1-7): " (parseMenuChoice 1 7)
  mFilter <- case choice of
    1 -> Just . ByKeyword  <$> askValid "  Keyword: " parseKeyword
    2 -> Just . ByCategory <$> askCategory allCategories
    3 -> Just . ByMonth    <$> askMonth "Month" (currentMonth st)
    4 -> Just . ByType     <$> askValid "  Type - (I)ncome or (E)xpense: " parseTxType
    5 -> do
      lo <- askValid "  Minimum amount: " parseAmount
      hi <- askValid "  Maximum amount: " (atLeast lo)
      pure (Just (ByAmountRange lo hi))
    6 -> do
      c <- askCategory allCategories
      m <- askMonth "Month" (currentMonth st)
      pure (Just (AllOf [ByCategory c, ByMonth m]))
    _ -> pure Nothing
  forM_ mFilter $ \f -> do
    let results = sortByDate (applyFilter f (stTransactions st))
    say ("\n  Results:\n" ++ renderTransactions results)
  where
    -- The Either monad inside a lambda-like local function: parse, then check.
    atLeast lo s = do
      hi <- parseAmount s
      if hi >= lo then Right hi
                  else Left ("Maximum must be at least " ++ formatMoney lo)

------------------------------------------------------------------------
-- 4. Delete
------------------------------------------------------------------------

deleteFlow :: AppState -> IO AppState
deleteFlow st
  | null (stTransactions st) = do
      section "DELETE TRANSACTION"
      say "  There are no transactions to delete.\n"
      pure st
  | otherwise = do
      section "DELETE TRANSACTION"
      say "  Most recent transactions:\n"
      say (renderTransactions (take 10 (latestFirst (stTransactions st))))
      mId <- askOptional "  ID to delete [Enter = cancel]: " parseInt
      case mId of
        Nothing -> cancelled st
        Just i  -> case deleteTransaction i (stTransactions st) of
          Left err -> showError err >> pure st
          Right (deleted, remaining) -> do
            say (renderTransactions [deleted])
            ok <- askYesNo "  Delete this transaction permanently? (y/n): "
            if not ok
              then cancelled st
              else do
                let st' = st { stTransactions = remaining }
                saveTxs st'
                showSuccess ("Transaction " ++ show i ++ " deleted.")
                pure st'

------------------------------------------------------------------------
-- 5. Budgets (a sub-menu, itself a recursive loop)
------------------------------------------------------------------------

budgetMenu :: AppState -> IO AppState
budgetMenu st = do
  section "MANAGE MONTHLY BUDGET"
  say $ unlines
    [ "  1. View budget status for a month"
    , "  2. Set or update a category budget"
    , "  3. Remove a category budget"
    , "  4. Copy all budgets from one month to another"
    , "  5. Back to main menu" ]
  choice <- askValid "  Budget option (1-5): " (parseMenuChoice 1 5)
  case choice of
    5 -> pure st
    _ -> do
      st' <- budgetAction choice st
      budgetMenu st'                  -- recursion: stay in the sub-menu

budgetAction :: Int -> AppState -> IO AppState
budgetAction 1 st = do
  ym <- askMonth "Month" (currentMonth st)
  say ("\n" ++ renderBudgetReport ym (budgetReport ym (stBudgets st) (stTransactions st)))
  say ("  Total budgeted for " ++ formatYearMonth ym ++ ": "
       ++ formatMoney (totalBudgeted ym (stBudgets st)) ++ "\n")
  pure st
budgetAction 2 st = do
  ym       <- askMonth "Month" (currentMonth st)
  category <- askCategory (categoriesFor Expense)
  forM_ (findBudget ym category (stBudgets st)) $ \old ->
    say ("  Current limit: " ++ formatMoney (budgetLimit old) ++ " (it will be replaced)\n")
  limit    <- askValid "  Monthly limit in rupees: " parseAmount
  let st' = st { stBudgets = setBudget (Budget ym category limit) (stBudgets st) }
  saveBs st'
  showSuccess ("Budget saved: " ++ show category ++ " " ++ formatMoney limit
               ++ " for " ++ formatYearMonth ym)
  say ("  " ++ describeStatus category (budgetStatus ym category (stBudgets st') (stTransactions st')) ++ "\n")
  pure st'
budgetAction 3 st = do
  ym       <- askMonth "Month" (currentMonth st)
  category <- askCategory (categoriesFor Expense)
  case removeBudget ym category (stBudgets st) of
    Left err -> showError err >> pure st
    Right bs -> do
      let st' = st { stBudgets = bs }
      saveBs st'
      showSuccess ("Removed the " ++ show category ++ " budget for " ++ formatYearMonth ym)
      pure st'
budgetAction 4 st = do
  let target = currentMonth st
  from <- askMonth "Copy FROM month" (fmap prevMonth target)
  to   <- askMonth "Copy TO month" (fmap nextMonth target)
  case copyBudgets from to (stBudgets st) of
    Left err -> showError err >> pure st
    Right bs -> do
      let st' = st { stBudgets = bs }
      saveBs st'
      showSuccess ("Copied " ++ show (length (budgetsForMonth from bs)) ++ " budgets from "
                   ++ formatYearMonth from ++ " to " ++ formatYearMonth to)
      pure st'
budgetAction _ st = pure st

------------------------------------------------------------------------
-- 6. Dashboard
------------------------------------------------------------------------

dashboard :: AppState -> IO ()
dashboard st = do
  section "FINANCIAL DASHBOARD"
  let txs = stTransactions st
  say (renderSummary "ALL TIME" (financialSummary txs))
  case currentMonth st of
    Nothing -> say "\n  Add some transactions to see monthly figures.\n"
    Just ym -> do
      say ("\n" ++ renderSummary ("THIS MONTH: " ++ formatYearMonth ym)
                                 (financialSummary (inMonth ym txs)))
      let alerts = budgetAlerts ym (stBudgets st) txs
      say "\n  Budget alerts:\n"
      if null alerts
        then say "  None - all budgets are under 80%.\n"
        else forM_ alerts $ \l -> showWarning (describeStatus (blCategory l) (blStatus l))

------------------------------------------------------------------------
-- 7. Category analytics
------------------------------------------------------------------------

categoryAnalytics :: AppState -> IO ()
categoryAnalytics st = do
  section "CATEGORY-WISE ANALYTICS"
  mMonth <- askOptional "  Month (MM-YYYY) [Enter = all time]: " parseYearMonth
  let txs   = maybe (stTransactions st) (\ym -> inMonth ym (stTransactions st)) mMonth
      label = maybe "all time" formatYearMonth mMonth
  say ("\n  Expenses by category - " ++ label ++ "\n")
  say (renderCategoryShares (categoryShares txs))
  say ("  Total expenses: " ++ formatMoney (totalExpenses txs) ++ "\n")
  say ("  Highest spending category: "
       ++ maybe "n/a" (\(c, m) -> show c ++ " (" ++ formatMoney m ++ ")")
                (highestSpendingCategory txs) ++ "\n")

------------------------------------------------------------------------
-- 8. Monthly comparison
------------------------------------------------------------------------

monthlyComparison :: AppState -> IO ()
monthlyComparison st = do
  section "MONTHLY SPENDING COMPARISON"
  let txs = stTransactions st
  say (renderMonthSummaries (monthlySummaries txs))
  unless (length (monthsPresent txs) < 2) $ do
    say "\n  Compare two months category by category:\n"
    let latest = currentMonth st
    first  <- askMonth "First month " (fmap prevMonth latest)
    second <- askMonth "Second month" latest
    say ("\n" ++ renderComparison (formatYearMonth first) (formatYearMonth second)
                                  (compareMonths first second txs))
    say ("  Total expenses: " ++ formatMoney (totalExpenses (inMonth first txs)) ++ " -> "
         ++ formatMoney (totalExpenses (inMonth second txs)) ++ "  ("
         ++ showChange (percentChange (totalExpenses (inMonth first txs))
                                      (totalExpenses (inMonth second txs))) ++ ")\n")

------------------------------------------------------------------------
-- 9. Smart insights
------------------------------------------------------------------------

smartInsights :: AppState -> IO ()
smartInsights st = do
  section "SMART SPENDING INSIGHTS"
  case latestInsights (stBudgets st) (stTransactions st) of
    Nothing -> say "  Add some transactions first - there is nothing to analyse yet.\n"
    Just (ym, insights) -> do
      say (renderInsights ym insights)
      say ("\n  " ++ formatYearMonth ym ++ " compared with the previous "
           ++ show historyMonths ++ " months:\n")
      say (renderComparison "3-month avg" (formatYearMonth ym) (historicalComparison ym (stTransactions st)))
      say "  Rules: unusual = 2x the category's typical expense; trend = more than 20% above\n\
          \  the 3-month average; reduce = discretionary category with 25%+ of expenses.\n"

------------------------------------------------------------------------
-- 10. Export report
------------------------------------------------------------------------

exportReport :: AppState -> IO ()
exportReport st = do
  section "EXPORT FINANCIAL REPORT"
  ym <- askMonth "Report month" (currentMonth st)
  let path = reportsDir ++ "/" ++ reportFileName ym
  result <- saveTextFile reportsDir path (buildReport ym st)
  either showError (const (showSuccess ("Report written to " ++ path))) result
