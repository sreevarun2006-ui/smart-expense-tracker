-- |
-- Module      : SampleData
-- Description : A realistic four-month dataset (Aug-Nov 2026) for
--               experimenting in GHCi and for the test suite.
--
-- The data is designed so that every insight rule has something to find
-- in November 2026:
--   * a Rs. 4,800 catering bill far above the usual ~Rs. 1,000 Food expense
--   * Food and Shopping spending well above their 3-month averages
--   * Food and Shopping each taking at least 25% of November's expenses
--   * six Food purchases in November (a spending pattern)
--   * no budgets for Rent, Health or Education (budget suggestions)
--
-- NOTE: 'mkTx' and 'mkBudget' use 'error' when a row is invalid. That is
-- acceptable ONLY here, in fixed test data written by hand; the real
-- program never uses 'error' on user or file input.
module SampleData
  ( sampleTransactions
  , sampleBudgets
  , november
  ) where

import Types
import Validation (buildTransaction, buildBudget)

november :: YearMonth
november = YearMonth 2026 11

mkTx :: (Int, String, String, String, String, String) -> Transaction
mkTx (i, d, a, t, c, desc) =
  either (\e -> error ("Bad sample row " ++ show i ++ ": " ++ e)) id
         (buildTransaction i d a t c desc)

mkBudget :: (String, String, String) -> Budget
mkBudget (m, c, l) = either (error . ("Bad sample budget: " ++)) id (buildBudget m c l)

sampleTransactions :: [Transaction]
sampleTransactions = map mkTx
  -- August 2026
  [ ( 1, "01-08-2026", "50000",   "Income",  "Salary",        "August salary")
  , ( 2, "05-08-2026", "12000",   "Expense", "Rent",          "August rent")
  , ( 3, "07-08-2026", "1200",    "Expense", "Food",          "Weekly groceries")
  , ( 4, "10-08-2026", "1850",    "Expense", "Utilities",     "Electricity bill")
  , ( 5, "12-08-2026", "500",     "Expense", "Transport",     "Metro card recharge")
  , ( 6, "14-08-2026", "900",     "Expense", "Food",          "Weekly groceries")
  , ( 7, "16-08-2026", "800",     "Expense", "Entertainment", "Movie night")
  , ( 8, "18-08-2026", "2000",    "Expense", "Shopping",      "T-shirts")
  , ( 9, "21-08-2026", "1100",    "Expense", "Food",          "Weekly groceries")
  , (10, "23-08-2026", "600",     "Expense", "Health",        "Pharmacy")
  , (11, "25-08-2026", "500",     "Expense", "Transport",     "Cab to airport")
  , (12, "28-08-2026", "1000",    "Expense", "Food",          "Weekly groceries")
  -- September 2026
  , (13, "01-09-2026", "50000",   "Income",  "Salary",        "September salary")
  , (14, "05-09-2026", "12000",   "Expense", "Rent",          "September rent")
  , (15, "06-09-2026", "1000",    "Expense", "Food",          "Weekly groceries")
  , (16, "09-09-2026", "1950",    "Expense", "Utilities",     "Electricity bill")
  , (17, "11-09-2026", "3000",    "Expense", "Education",     "Online Haskell course")
  , (18, "13-09-2026", "1300",    "Expense", "Food",          "Weekly groceries")
  , (19, "15-09-2026", "6000",    "Income",  "Freelance",     "Logo design project")
  , (20, "17-09-2026", "1500",    "Expense", "Shopping",      "Running shoes")
  , (21, "19-09-2026", "1200",    "Expense", "Entertainment", "Concert tickets")
  , (22, "20-09-2026", "900",     "Expense", "Food",          "Weekly groceries")
  , (23, "24-09-2026", "1000",    "Expense", "Transport",     "Metro card recharge")
  , (24, "27-09-2026", "1100",    "Expense", "Food",          "Weekly groceries")
  -- October 2026
  , (25, "01-10-2026", "50000",   "Income",  "Salary",        "October salary")
  , (26, "05-10-2026", "12000",   "Expense", "Rent",          "October rent")
  , (27, "06-10-2026", "1150",    "Expense", "Food",          "Weekly groceries")
  , (28, "09-10-2026", "2100",    "Expense", "Utilities",     "Electricity bill")
  , (29, "12-10-2026", "950",     "Expense", "Food",          "Weekly groceries")
  , (30, "14-10-2026", "1500",    "Expense", "Health",        "Doctor consultation")
  , (31, "18-10-2026", "2500",    "Expense", "Shopping",      "Diwali gifts")
  , (32, "19-10-2026", "1200",    "Expense", "Food",          "Weekly groceries")
  , (33, "22-10-2026", "900",     "Expense", "Entertainment", "Streaming subscriptions")
  , (34, "25-10-2026", "1500",    "Expense", "Transport",     "Train tickets home")
  , (35, "27-10-2026", "1000",    "Expense", "Food",          "Weekly groceries")
  -- November 2026
  , (36, "01-11-2026", "50000",   "Income",  "Salary",        "November salary")
  , (37, "05-11-2026", "12000",   "Expense", "Rent",          "November rent")
  , (38, "06-11-2026", "1100",    "Expense", "Food",          "Weekly groceries")
  , (39, "08-11-2026", "2000",    "Expense", "Utilities",     "Electricity bill")
  , (40, "10-11-2026", "3500",    "Expense", "Shopping",      "Winter jacket")
  , (41, "12-11-2026", "1000",    "Expense", "Food",          "Weekly groceries")
  , (42, "14-11-2026", "8000",    "Income",  "Freelance",     "Website project")
  , (43, "15-11-2026", "4800",    "Expense", "Food",          "Birthday party catering")
  , (44, "16-11-2026", "500",     "Expense", "Transport",     "Metro card recharge")
  , (45, "18-11-2026", "2500",    "Expense", "Shopping",      "Phone accessories")
  , (46, "19-11-2026", "1200",    "Expense", "Food",          "Weekly groceries")
  , (47, "21-11-2026", "1000",    "Expense", "Entertainment", "Bowling with friends")
  , (48, "22-11-2026", "1000",    "Expense", "Transport",     "Cab rides")
  , (49, "24-11-2026", "3500",    "Expense", "Shopping",      "Formal shoes")
  , (50, "26-11-2026", "950",     "Expense", "Food",          "Weekly groceries")
  , (51, "28-11-2026", "1050",    "Expense", "Food",          "Weekly groceries")
  , (52, "29-11-2026", "600",     "Expense", "Health",        "Pharmacy")
  ]

sampleBudgets :: [Budget]
sampleBudgets = map mkBudget
  [ ("10-2026", "Food",          "5000")
  , ("10-2026", "Shopping",      "3000")
  , ("10-2026", "Transport",     "2000")
  , ("11-2026", "Food",          "6000")
  , ("11-2026", "Shopping",      "5000")
  , ("11-2026", "Transport",     "2000")
  , ("11-2026", "Entertainment", "1500")
  , ("11-2026", "Utilities",     "2500")
  ]
