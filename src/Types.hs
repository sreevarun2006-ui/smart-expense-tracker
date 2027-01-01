-- |
-- Module      : Types
-- Description : The complete data model of the Smart Expense Tracker.
--
-- Every other module imports this one. It contains only:
--   * algebraic data types (ADTs) describing the domain, and
--   * small pure helper functions that belong to those types.
--
-- There is no IO anywhere in this file.
module Types
  ( -- * Transactions
    TxType (..)
  , Category (..)
  , Transaction (..)
  , allCategories
  , isAllowedFor
  , categoriesFor
  , isDiscretionary
    -- * Dates
  , Date            -- type only: build dates with 'mkDate'
  , dateDay
  , dateMonth
  , dateYear
  , mkDate
  , isLeapYear
  , daysInMonth
  , formatDate
    -- * Months
  , YearMonth (..)
  , toYearMonth
  , nextMonth
  , prevMonth
  , formatYearMonth
  , formatMonthCode
    -- * Budgets
  , Budget (..)
  , BudgetStatus (..)
  , BudgetLine (..)
    -- * Analytics results
  , FinancialSummary (..)
  , MonthSummary (..)
  , CategoryComparison (..)
    -- * Searching
  , Filter (..)
    -- * Insights
  , Insight (..)
    -- * Application state
  , AppState (..)
  , emptyState
  ) where

import Money (Money)

------------------------------------------------------------------------
-- Transaction type and categories
------------------------------------------------------------------------

-- | A SUM TYPE: a transaction is EITHER income OR an expense, never both.
--
-- deriving gives us, for free:
--   Show    – convert to text      (show Income == "Income")
--   Eq, Ord – compare and sort
--   Enum    – [Income ..]          (list ranges)
--   Bounded – minBound / maxBound  (first and last constructor)
data TxType = Income | Expense
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Fixed set of categories. Using constructors instead of free text
-- makes typos such as "food" vs "Food" impossible: the compiler
-- rejects any category that does not exist.
data Category
  = Salary
  | Freelance
  | Food
  | Transport
  | Rent
  | Utilities
  | Entertainment
  | Shopping
  | Health
  | Education
  | Other
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Every category, generated automatically from Enum + Bounded.
-- If a category is added above, this list updates itself.
allCategories :: [Category]
allCategories = [minBound .. maxBound]

-- | Which categories make sense for which transaction type?
-- PATTERN MATCHING on both arguments. The equations are tried top to
-- bottom; '_' is a wildcard matching anything.
isAllowedFor :: TxType -> Category -> Bool
isAllowedFor Income  Salary    = True
isAllowedFor Income  Freelance = True
isAllowedFor Income  Other     = True
isAllowedFor Income  _         = False
isAllowedFor Expense Salary    = False
isAllowedFor Expense Freelance = False
isAllowedFor Expense _         = True

-- | LIST COMPREHENSION: "all categories c, such that c is allowed for t".
-- Used to build the category menu shown to the user.
categoriesFor :: TxType -> [Category]
categoriesFor t = [ c | c <- allCategories, isAllowedFor t c ]

-- | Non-essential categories where spending can usually be reduced.
-- Used by the Insights module for recommendations.
isDiscretionary :: Category -> Bool
isDiscretionary Food          = True
isDiscretionary Entertainment = True
isDiscretionary Shopping      = True
isDiscretionary _             = False

-- | A PRODUCT TYPE (record): a transaction has ALL of these fields.
-- Record syntax automatically creates accessor functions, e.g.
-- @txAmount :: Transaction -> Money@.
data Transaction = Transaction
  { txId          :: Int
  , txDate        :: Date
  , txAmount      :: Money      -- always positive; 'txType' gives the direction
  , txType        :: TxType
  , txCategory    :: Category
  , txDescription :: String
  } deriving (Show, Eq)

------------------------------------------------------------------------
-- Dates  (displayed and entered as DD-MM-YYYY)
------------------------------------------------------------------------

-- | A calendar date.
--
-- IMPORTANT DESIGN POINT: the fields are declared in the order
-- year, month, day. The derived 'Ord' instance compares fields in
-- declaration order, so sorting Dates is automatically chronological,
-- even though we DISPLAY them as DD-MM-YYYY. Display format and internal
-- representation are deliberately separate.
--
-- The constructor is not exported, so the only way to create a Date is
-- 'mkDate', which rejects impossible dates like 30-02-2025.
data Date = Date
  { dateYear  :: Int
  , dateMonth :: Int
  , dateDay   :: Int
  } deriving (Show, Eq, Ord)

-- | SMART CONSTRUCTOR returning 'Maybe'.
-- Arguments are in DD-MM-YYYY order to match how users write dates.
--
-- >>> mkDate 29 2 2024
-- Just (Date {dateYear = 2024, dateMonth = 2, dateDay = 29})
-- >>> mkDate 29 2 2025
-- Nothing
mkDate :: Int -> Int -> Int -> Maybe Date
mkDate d m y
  | y < 1900 || y > 2100      = Nothing
  | m < 1    || m > 12        = Nothing
  | d < 1    || d > daysInMonth m y = Nothing
  | otherwise                 = Just (Date y m d)

-- | Gregorian leap-year rule, written with GUARDS:
-- divisible by 400 -> leap; by 100 -> not leap; by 4 -> leap.
isLeapYear :: Int -> Bool
isLeapYear y
  | y `mod` 400 == 0 = True
  | y `mod` 100 == 0 = False
  | y `mod` 4   == 0 = True
  | otherwise        = False

-- | Number of days in month @m@ of year @y@.
-- Pattern matching on the month number, with a guard for February.
daysInMonth :: Int -> Int -> Int
daysInMonth 2 y
  | isLeapYear y = 29
  | otherwise    = 28
daysInMonth m _
  | m `elem` [4, 6, 9, 11] = 30
  | otherwise              = 31

-- | Display a date as DD-MM-YYYY.
--
-- >>> fmap formatDate (mkDate 5 3 2026)
-- Just "05-03-2026"
formatDate :: Date -> String
formatDate (Date y m d) = pad d ++ "-" ++ pad m ++ "-" ++ show y
  where
    pad n = if n < 10 then '0' : show n else show n

------------------------------------------------------------------------
-- Year-month (used for monthly budgets and comparisons)
------------------------------------------------------------------------

-- | A month of a particular year. Field order again gives a
-- chronological derived 'Ord'.
data YearMonth = YearMonth
  { ymYear  :: Int
  , ymMonth :: Int
  } deriving (Show, Eq, Ord)

-- | Which month does a date belong to?
toYearMonth :: Date -> YearMonth
toYearMonth (Date y m _) = YearMonth y m

-- | The following month, rolling December over into the next year.
-- Together with 'iterate', this lets us build the (lazy, infinite)
-- list of months  iterate nextMonth start.
nextMonth :: YearMonth -> YearMonth
nextMonth (YearMonth y m)
  | m == 12   = YearMonth (y + 1) 1
  | otherwise = YearMonth y (m + 1)

-- | The previous month, rolling January back into the previous year.
prevMonth :: YearMonth -> YearMonth
prevMonth (YearMonth y m)
  | m == 1    = YearMonth (y - 1) 12
  | otherwise = YearMonth y (m - 1)

-- | Display as e.g. "Nov 2026".
formatYearMonth :: YearMonth -> String
formatYearMonth (YearMonth y m) = monthName ++ " " ++ show y
  where
    names     = ["Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec"]
    -- Safe lookup without (!!): if m were out of range we get "???",
    -- never a crash.
    monthName = case drop (m - 1) names of
                  (n : _) | m >= 1 -> n
                  _                -> "???"

-- | Display as MM-YYYY, e.g. "11-2026" — the same format users type,
-- and the format stored in budgets.csv.
formatMonthCode :: YearMonth -> String
formatMonthCode (YearMonth y m) = (if m < 10 then "0" else "") ++ show m ++ "-" ++ show y

------------------------------------------------------------------------
-- Budgets
------------------------------------------------------------------------

-- | A spending limit for one category in one month.
data Budget = Budget
  { budgetMonth    :: YearMonth
  , budgetCategory :: Category
  , budgetLimit    :: Money
  } deriving (Show, Eq)

-- | The result of checking spending against a budget.
-- Each constructor carries exactly the data that case needs:
--
--   NoBudgetSet               – no limit defined for this category/month
--   WithinBudget pct left     – under 80% used; 'left' is the remaining amount
--   NearLimit    pct left     – 80% to 99% used: a WARNING
--   OverBudget   pct over     – 100% or more used; 'over' is the overspent amount
--
-- Functions that receive a BudgetStatus must handle all four cases;
-- compiling with -Wall warns us if one is forgotten.
data BudgetStatus
  = NoBudgetSet
  | WithinBudget Integer Money
  | NearLimit    Integer Money
  | OverBudget   Integer Money
  deriving (Show, Eq)

-- | One row of the monthly budget report.
-- 'blLimit' is a 'Maybe' because a category can have spending but no
-- budget; the type forces every display function to handle that case.
data BudgetLine = BudgetLine
  { blCategory :: Category
  , blLimit    :: Maybe Money
  , blSpent    :: Money
  , blStatus   :: BudgetStatus
  } deriving (Show, Eq)

------------------------------------------------------------------------
-- Analytics results
------------------------------------------------------------------------

-- | The numbers shown on the financial dashboard.
-- Fields that may not exist (no income -> no savings rate; no expenses
-- -> no top category) are 'Maybe', so the dashboard cannot forget them.
data FinancialSummary = FinancialSummary
  { fsIncome         :: Money
  , fsExpenses       :: Money
  , fsBalance        :: Money
  , fsSavingsPct     :: Maybe Integer
  , fsTxCount        :: Int
  , fsTopCategory    :: Maybe (Category, Money)
  , fsLargestExpense :: Maybe Transaction
  } deriving (Show, Eq)

-- | Income, expenses and balance of a single month.
data MonthSummary = MonthSummary
  { msMonth      :: YearMonth
  , msIncome     :: Money
  , msExpenses   :: Money
  , msBalance    :: Money
  , msSavingsPct :: Maybe Integer
  } deriving (Show, Eq)

-- | Spending in one category in two months, and the change between them.
-- 'ccChangePct' is 'Nothing' when the first month had no spending
-- (a percentage change from zero is undefined).
data CategoryComparison = CategoryComparison
  { ccCategory  :: Category
  , ccFirst     :: Money
  , ccSecond    :: Money
  , ccChangePct :: Maybe Integer
  } deriving (Show, Eq)

------------------------------------------------------------------------
-- Search filters
------------------------------------------------------------------------

-- | A small "query language" for searching transactions.
--
-- 'AllOf' contains a list of Filters, so this is a RECURSIVE data type:
-- a filter can be built out of other filters, e.g.
--
--   AllOf [ByCategory Food, ByMonth (YearMonth 2026 10)]
--
-- The Transactions module turns a Filter into a predicate function.
data Filter
  = ByCategory    Category
  | ByType        TxType
  | ByMonth       YearMonth
  | ByKeyword     String
  | ByAmountRange Money Money      -- inclusive minimum and maximum
  | AllOf         [Filter]
  deriving (Show, Eq)

------------------------------------------------------------------------
-- Smart insights
------------------------------------------------------------------------

-- | One piece of advice produced by the (pure, rule-based) Insights module.
-- Each constructor carries the numbers needed to explain the advice, so
-- the user can always see WHY an insight was generated.
--
--   SavingsAdvice      pct shortfall      – savings rate vs the 20% target;
--                                           shortfall = extra saving needed
--   UnusualTransaction tx typical         – tx is at least 2x the typical
--                                           amount for its category
--   SpendingIncrease   cat now avg pct    – this month vs the average of the
--                                           previous 3 months
--   ReduceSpending     cat spent share    – a discretionary category takes a
--                                           large share of expenses
--   FrequentSpending   cat count avg      – many small purchases in a category
--   BudgetSuggestion   cat limit          – suggested limit for a category
--                                           that has no budget yet
data Insight
  = SavingsAdvice      Integer Money
  | UnusualTransaction Transaction Money
  | SpendingIncrease   Category Money Money Integer
  | ReduceSpending     Category Money Integer
  | FrequentSpending   Category Int Money
  | BudgetSuggestion   Category Money
  deriving (Show, Eq)

------------------------------------------------------------------------
-- Application state
------------------------------------------------------------------------

-- | Everything the program knows at one moment.
--
-- IMMUTABILITY: an AppState is never modified. Adding a transaction
-- produces a NEW AppState; the main loop then calls itself with the new
-- value. There are no global or mutable variables in the program.
data AppState = AppState
  { stTransactions :: [Transaction]
  , stBudgets      :: [Budget]
  } deriving (Show, Eq)

-- | The state used when no data files exist yet.
emptyState :: AppState
emptyState = AppState { stTransactions = [], stBudgets = [] }
