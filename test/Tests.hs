-- |
-- Module      : Main (test suite)
-- Description : Dependency-free unit tests for the pure core.
--
-- Run with:   runghc -isrc -iweb -itest test/Tests.hs
--
-- Because almost all of the application is made of PURE functions,
-- testing is simple: call a function with known input and compare the
-- result with the expected value. No files, no keyboard, no mocking.
--
-- The tiny test framework below is itself functional: a test is just a
-- value of type 'Test', and the runner is a fold over a list of them.
module Main (main) where

import Data.List  (isInfixOf)
import Data.Maybe (isNothing)
import System.Exit (exitFailure, exitSuccess)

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
import SampleData
import Http    (Request (..), Response (..), parseRequest, urlEncode, urlDecode)
import Html    (escapeHtml)
import WebApp  (Effect (..), Outcome (..), handle, isoDateToDmy, parseMonthInput)

------------------------------------------------------------------------
-- A minimal test framework
------------------------------------------------------------------------

-- | A test has a name and either passes or fails with an explanation.
data Test = Test String (Maybe String)     -- Nothing = passed

-- | Compare an expected value with the actual one.
check :: (Eq a, Show a) => String -> a -> a -> Test
check name expected actual
  | expected == actual = Test name Nothing
  | otherwise          = Test name (Just ("expected " ++ show expected
                                          ++ "\n          but got  " ++ show actual))

-- | A test that a condition holds.
assert :: String -> Bool -> Test
assert name ok = Test name (if ok then Nothing else Just "condition was False")

isLeft' :: Either a b -> Bool
isLeft' = either (const True) (const False)

------------------------------------------------------------------------
-- Helpers for building test values
------------------------------------------------------------------------

date :: Int -> Int -> Int -> Date
date d m y = maybe (error "bad test date") id (mkDate d m y)

tx :: Int -> String -> String -> String -> String -> Transaction
tx i d a t c = either error id (buildTransaction i d a t c "test")

nov, oct, aug :: YearMonth
nov = YearMonth 2026 11
oct = YearMonth 2026 10
aug = YearMonth 2026 8

------------------------------------------------------------------------
-- Tests, grouped by module
------------------------------------------------------------------------

moneyTests :: [Test]
moneyTests =
  [ check "parseMoney whole rupees"        (Right (fromPaise 125000)) (parseMoney "1250")
  , check "parseMoney one decimal"         (Right (fromPaise 125050)) (parseMoney "1250.5")
  , check "parseMoney two decimals"        (Right (fromPaise 125055)) (parseMoney "1250.55")
  , check "parseMoney leading dot"         (Right (fromPaise 75))     (parseMoney ".75")
  , assert "parseMoney rejects letters"    (isLeft' (parseMoney "12a"))
  , assert "parseMoney rejects negative"   (isLeft' (parseMoney "-5"))
  , assert "parseMoney rejects 3 decimals" (isLeft' (parseMoney "1.234"))
  , assert "parseMoney rejects two dots"   (isLeft' (parseMoney "1.2.3"))
  , assert "parseMoney rejects empty"      (isLeft' (parseMoney "   "))
  , check "no floating-point error: 0.10 + 0.20 == 0.30"
          (parseMoney "0.30") (addMoney <$> parseMoney "0.10" <*> parseMoney "0.20")
  , check "formatMoney Indian grouping"    "Rs. 1,23,45,678.90" (formatMoney (fromPaise 1234567890))
  , check "formatMoney small amount"       "Rs. 0.05"           (formatMoney (fromPaise 5))
  , check "formatMoney negative"           "-Rs. 50.00"         (formatMoney (fromPaise (-5000)))
  , check "showMoneyPlain / parseMoney round trip"
          (Right (fromPaise 99901)) (parseMoney (showMoneyPlain (fromPaise 99901)))
  , check "percentage 85%"                 (Just 85) (percentage (fromRupees 850) (fromRupees 1000))
  , check "percentage of zero is Nothing"  Nothing   (percentage (fromRupees 1) zeroMoney)
  , check "divideMoney by zero is Nothing" Nothing   (divideMoney (fromRupees 100) 0)
  , check "sumMoney of empty list is zero" zeroMoney (sumMoney [])
  , check "percentOf 20% of 5000"          (fromRupees 1000) (percentOf 20 (fromRupees 5000))
  , check "roundUpTo next 500"             (fromRupees 4500) (roundUpTo (fromRupees 500) (fromRupees 4267))
  , check "roundUpTo exact multiple"       (fromRupees 4500) (roundUpTo (fromRupees 500) (fromRupees 4500))
  ]

typesTests :: [Test]
typesTests =
  [ assert "29-02-2024 exists (leap year)"     (mkDate 29 2 2024 /= Nothing)
  , check  "29-02-2025 does not exist"         Nothing (mkDate 29 2 2025)
  , check  "29-02-1900 does not exist (century rule)" Nothing (mkDate 29 2 1900)
  , assert "29-02-2000 exists (400 rule)"      (mkDate 29 2 2000 /= Nothing)
  , check  "31-04 does not exist"              Nothing (mkDate 31 4 2026)
  , check  "month 13 rejected"                 Nothing (mkDate 1 13 2026)
  , assert "dates sort chronologically"        (date 31 12 2025 < date 1 1 2026)
  , check  "formatDate pads with zeros"        "05-03-2026" (formatDate (date 5 3 2026))
  , check  "nextMonth rolls over December"     (YearMonth 2027 1) (nextMonth (YearMonth 2026 12))
  , check  "prevMonth rolls back January"      (YearMonth 2025 12) (prevMonth (YearMonth 2026 1))
  , check  "formatYearMonth"                   "Nov 2026" (formatYearMonth nov)
  , check  "formatMonthCode"                   "03-2026" (formatMonthCode (YearMonth 2026 3))
  , check  "income categories"                 [Salary, Freelance, Other] (categoriesFor Income)
  , assert "Salary is not an expense category" (Salary `notElem` categoriesFor Expense)
  ]

validationTests :: [Test]
validationTests =
  [ check  "splitOn"                         ["05", "11", "2026"] (splitOn '-' "05-11-2026")
  , check  "splitOn keeps empty parts"       ["a", "", "b"] (splitOn ',' "a,,b")
  , check  "parseDate DD-MM-YYYY"            (Right (date 5 11 2026)) (parseDate "05-11-2026")
  , check  "parseDate single digits"         (Right (date 5 3 2026)) (parseDate "5-3-2026")
  , assert "parseDate rejects YYYY-MM-DD"    (isLeft' (parseDate "2026-11-05"))
  , assert "parseDate rejects slashes"       (isLeft' (parseDate "05/11/2026"))
  , assert "parseDate rejects 30-02"         (isLeft' (parseDate "30-02-2026"))
  , check  "parseYearMonth"                  (Right nov) (parseYearMonth "11-2026")
  , assert "parseYearMonth rejects 13-2026"  (isLeft' (parseYearMonth "13-2026"))
  , check  "parseAmount zero rejected"       (Left "Amount must be greater than zero") (parseAmount "0")
  , assert "parseAmount above 1 crore rejected" (isLeft' (parseAmount "100000001"))
  , check  "parseCategory ignores case"      (Right Food) (parseCategory "  fOoD ")
  , assert "parseCategory unknown"           (isLeft' (parseCategory "Pizza"))
  , check  "parseTxType short form"          (Right Expense) (parseTxType "E")
  , assert "parseDescription empty rejected" (isLeft' (parseDescription "   "))
  , check  "parseMenuChoice in range"        (Right 3) (parseMenuChoice 1 11 "3")
  , assert "parseMenuChoice out of range"    (isLeft' (parseMenuChoice 1 11 "12"))
  , assert "parseMenuChoice not a number"    (isLeft' (parseMenuChoice 1 11 "two"))
  , check  "parseCategoryChoice by number"   (Right Transport) (parseCategoryChoice (categoriesFor Expense) "2")
  , check  "parseCategoryChoice by name"     (Right Rent) (parseCategoryChoice (categoriesFor Expense) "rent")
  , assert "parseCategoryChoice out of range" (isLeft' (parseCategoryChoice (categoriesFor Expense) "0"))
  , assert "Salary cannot be an expense"     (isLeft' (buildTransaction 1 "01-11-2026" "10" "Expense" "Salary" "x"))
  , assert "first error wins (Either monad)"
           (buildTransaction 1 "99-99-2026" "abc" "x" "y" "" == Left "99-99-2026 is not a real calendar date")
  , assert "Budget for Salary rejected"      (isLeft' (buildBudget "11-2026" "Salary" "100"))
  ]

transactionTests :: [Test]
transactionTests =
  [ check  "nextId of empty list"            1 (nextId [])
  , check  "nextId fills the first gap"      3 (nextId [t1, t2, t4])
  , check  "nextId after last"               53 (nextId sampleTransactions)
  , check  "deleteTransaction missing ID"    (Left "No transaction found with ID 99")
                                             (fmap (map txId . snd) (deleteTransaction 99 small))
  , check  "deleteTransaction result"        (Right [1, 4]) (fmap (map txId . snd) (deleteTransaction 2 small))
  , check  "IMMUTABILITY: original unchanged after delete" [1, 2, 4]
           (const (map txId small) (deleteTransaction 2 small))
  , check  "addTransaction keeps date order" [1, 2, 3, 4]
           (map txId (addTransaction (tx 3 "15-11-2026" "10" "Expense" "Food") small))
  , check  "keyword search is case-insensitive" [3, 6, 9, 12]
           (map txId (take 4 (searchByKeyword "GROCERIES" sampleTransactions)))
  , check  "AllOf filter (Food in Oct 2026)" 4
           (length (applyFilter (AllOf [ByCategory Food, ByMonth oct]) sampleTransactions))
  , check  "empty AllOf matches everything"  (length sampleTransactions)
           (length (applyFilter (AllOf []) sampleTransactions))
  , check  "amount range filter"             [2, 14, 19, 26, 37, 42]
           (map txId (applyFilter (ByAmountRange (fromRupees 5000) (fromRupees 12000)) sampleTransactions))
  , check  "latestMonth of empty list"       Nothing (latestMonth [])
  , check  "latestMonth of sample"           (Just nov) (latestMonth sampleTransactions)
  , check  "monthsPresent"                   [aug, YearMonth 2026 9, oct, nov] (monthsPresent sampleTransactions)
  , check  "topByAmount"                     [1, 13, 25, 36] (map txId (topByAmount 4 sampleTransactions))
  ]
  where
    t1 = tx 1 "01-11-2026" "100" "Income" "Salary"
    t2 = tx 2 "02-11-2026" "50" "Expense" "Food"
    t4 = tx 4 "20-11-2026" "20" "Expense" "Food"
    small = [t1, t2, t4]

budgetTests :: [Test]
budgetTests =
  [ check "79% is within budget"        (WithinBudget 79 (fromRupees 210)) (classifyUsage (fromRupees 790) (fromRupees 1000))
  , check "80% is a warning"            (NearLimit 80 (fromRupees 200))    (classifyUsage (fromRupees 800) (fromRupees 1000))
  , check "100% is a warning, not over" (NearLimit 100 zeroMoney)          (classifyUsage (fromRupees 1000) (fromRupees 1000))
  , check "over the limit"              (OverBudget 101 (fromRupees 10))   (classifyUsage (fromRupees 1010) (fromRupees 1000))
  , check "zero limit gives NoBudgetSet" NoBudgetSet                       (classifyUsage (fromRupees 5) zeroMoney)
  , check "Food spent in Nov"           (fromRupees 10100) (spentInCategory nov Food sampleTransactions)
  , check "no budget for Rent"          NoBudgetSet (budgetStatus nov Rent sampleBudgets sampleTransactions)
  , check "Food over budget in Nov"     (OverBudget 168 (fromRupees 4100))
                                        (budgetStatus nov Food sampleBudgets sampleTransactions)
  , check "alerts in Nov"               [Food, Utilities, Shopping]
                                        (map blCategory (budgetAlerts nov sampleBudgets sampleTransactions))
  , check "setBudget replaces, not duplicates" (length sampleBudgets)
          (length (setBudget (Budget nov Food (fromRupees 9000)) sampleBudgets))
  , check "setBudget new value stored"  (Just (fromRupees 9000))
          (fmap budgetLimit (findBudget nov Food (setBudget (Budget nov Food (fromRupees 9000)) sampleBudgets)))
  , assert "removeBudget missing"       (isLeft' (removeBudget nov Health sampleBudgets))
  , assert "copyBudgets from empty month" (isLeft' (copyBudgets aug nov sampleBudgets))
  , check "copyBudgets Oct -> Dec"      3
          (either (const 0) (length . budgetsForMonth (YearMonth 2026 12)) (copyBudgets oct (YearMonth 2026 12) sampleBudgets))
  , check "income never triggers a budget warning" Nothing
          (checkNewExpense (tx 99 "20-11-2026" "100" "Income" "Salary") sampleBudgets sampleTransactions)
  , check "totalBudgeted Nov"           (fromRupees 17000) (totalBudgeted nov sampleBudgets)
  ]

analyticsTests :: [Test]
analyticsTests =
  [ check "total income"                (fromRupees 214000) (totalIncome sampleTransactions)
  , check "total expenses"              (fromRupees 108900) (totalExpenses sampleTransactions)
  , check "balance"                     (fromRupees 105100) (balance sampleTransactions)
  , check "savings percentage"          (Just 49) (savingsPercentage sampleTransactions)
  , check "savings of empty list"       Nothing (savingsPercentage [])
  , check "negative savings"            (Just (-50))
          (savingsPercentage [tx 1 "01-09-2026" "1000" "Income" "Salary", tx 2 "02-09-2026" "1500" "Expense" "Food"])
  , check "highest category"            (Just (Rent, fromRupees 48000)) (highestSpendingCategory sampleTransactions)
  , check "highest category of empty"   Nothing (highestSpendingCategory [])
  , check "category totals add up"      (totalExpenses sampleTransactions)
          (sumMoney (map snd (categorySummary sampleTransactions)))
  , check "lastNMonths crosses a year"  [YearMonth 2025 11, YearMonth 2025 12, YearMonth 2026 1]
          (lastNMonths 3 (YearMonth 2026 1))
  , check "percentChange +25%"          (Just 25) (percentChange (fromRupees 1000) (fromRupees 1250))
  , check "percentChange from zero"     Nothing (percentChange zeroMoney (fromRupees 1))
  , check "running balance ends at the balance" (Just (balance sampleTransactions))
          (fmap snd (lastMaybe (runningBalance sampleTransactions)))
  , check "LAZINESS: first 3 running balances" [fromRupees 50000, fromRupees 38000, fromRupees 36800]
          (map snd (take 3 (runningBalance sampleTransactions)))
  , check "monthly summaries count"     4 (length (monthlySummaries sampleTransactions))
  , check "Nov savings rate"            (Just 36) (msSavingsPct (summariseMonth nov sampleTransactions))
  , check "empty dashboard"             0 (fsTxCount (financialSummary []))
  , check "compare Oct -> Nov Food"     (Just (Just 134))
          (lookup Food [ (ccCategory c, ccChangePct c) | c <- compareMonths oct nov sampleTransactions ])
  ]
  where
    lastMaybe xs = if null xs then Nothing else Just (last xs)

insightTests :: [Test]
insightTests =
  [ check  "number of Nov insights"         11 (length novInsights)
  , check  "savings insight first"          (Just 1) (fmap insightPriority (safeHead novInsights))
  , assert "catering bill flagged as unusual"
           (any isCatering novInsights)
  , assert "ordinary groceries not unusual"
           (not (any isGroceriesUnusual novInsights))
  , check  "Food increase is 136%"          [136] [ p | SpendingIncrease Food _ _ p <- novInsights ]
  , check  "reduce suggestions"             [Food, Shopping] [ c | ReduceSpending c _ _ <- novInsights ]
  , check  "frequent Food purchases"        [6] [ n | FrequentSpending Food n _ <- novInsights ]
  , check  "budget suggestions"             [Rent, Health, Education] [ c | BudgetSuggestion c _ <- novInsights ]
  , check  "no data -> no insights"         [] (generateInsights nov [] [])
  , check  "no data -> latestInsights Nothing" True (isNothing (latestInsights [] []))
  , check  "first month has no trend insights" []
           [ c | SpendingIncrease c _ _ _ <- generateInsights aug [] sampleTransactions ]
  , check  "low savings message"            True
           ("below the 20% target" `isInfixOf` describeInsight (SavingsAdvice 10 (fromRupees 500)))
  ]
  where
    novInsights = generateInsights nov sampleBudgets sampleTransactions
    isCatering (UnusualTransaction t _) = txId t == 43
    isCatering _                        = False
    isGroceriesUnusual (UnusualTransaction t _) = txDescription t == "Weekly groceries"
    isGroceriesUnusual _                        = False
    safeHead xs = if null xs then Nothing else Just (head xs)

storageTests :: [Test]
storageTests =
  [ check  "parse simple CSV line"     (Right ["a", "b", "c"]) (parseCsvLine "a,b,c")
  , check  "parse quoted comma"        (Right ["1", "Lunch, dinner"]) (parseCsvLine "1,\"Lunch, dinner\"")
  , check  "parse escaped quote"       (Right ["say \"hi\""]) (parseCsvLine "\"say \"\"hi\"\"\"")
  , check  "parse empty fields"        (Right ["a", "", "c", ""]) (parseCsvLine "a,,c,")
  , assert "unterminated quote"        (isLeft' (parseCsvLine "a,\"oops"))
  , assert "text after closing quote"  (isLeft' (parseCsvLine "\"a\"b,c"))
  , check  "escapeField plain"         "Food" (escapeField "Food")
  , check  "escapeField comma"         "\"a, b\"" (escapeField "a, b")
  , check  "transactions round trip"   (LoadResult sampleTransactions [])
           (parseTransactionsCsv (renderTransactionsCsv sampleTransactions))
  , check  "tricky description round trip" [tricky]
           (loaded (parseTransactionsCsv (renderTransactionsCsv [tricky])))
  , check  "budgets round trip"        (length sampleBudgets)
           (length (loaded (parseBudgetsCsv (renderBudgetsCsv sampleBudgets))))
  , check  "malformed rows skipped"    [1, 9] (map txId (loaded badLoad))
  , check  "one warning per bad row"   8 (length (warnings badLoad))
  , assert "warning names the line"    (any ("Line 3 skipped" `isInfixOf`) (warnings badLoad))
  , assert "duplicate ID reported"     (any ("duplicate transaction ID 1" `isInfixOf`) (warnings badLoad))
  , check  "empty file"                (LoadResult [] []) (parseTransactionsCsv "")
  , check  "header only"               (LoadResult [] []) (parseTransactionsCsv "id,date,amount,type,category,description\n")
  ]
  where
    tricky = either error id
      (buildTransaction 7 "05-11-2026" "450" "Expense" "Food" "Lunch, with \"Ravi\"")
    badLoad = parseTransactionsCsv $ '\xFEFF' : unlines
      [ "id,date,amount,type,category,description"
      , "1,05-11-2026,450,Expense,Food,Lunch"
      , "2,31-02-2026,100,Expense,Food,Bad date"
      , "3,05-11-2026,abc,Expense,Food,Bad amount"
      , "4,05-11-2026,100,Expense,Pizza,Bad category"
      , "5,05-11-2026,100,Expense"
      , ""
      , "1,06-11-2026,200,Expense,Food,Duplicate id"
      , "6,07-11-2026,-5,Expense,Food,Negative\r"
      , "7,07-11-2026,999,Income,Food,Wrong category"
      , "8,\"07-11-2026,99,Income,Salary,Broken quote"
      , "9,08-11-2026,50000,Income,Salary,\"Salary, November\"\r"
      ]

renderTests :: [Test]
renderTests =
  [ check  "bar 70%"                   "[#######...]" (bar 10 70)
  , check  "bar caps at 100%"          "[##########]" (bar 10 250)
  , check  "showChange positive"       "+25%" (showChange (Just 25))
  , check  "showChange new"            "new" (showChange Nothing)
  , check  "wrapText"                  ["one two", "three"] (wrapText 7 "one two three")
  , assert "wrapText never splits an amount"
           (all (not . ("Rs." `isSuffixOf'`)) (wrapText 20 "a long line costing Rs. 10,100.00 in total"))
  , check  "fit pads"                  "ab   " (fit 5 "ab")
  , check  "fit shortens"              "abc.." (fit 5 "abcdefgh")
  , assert "report has every section"
           (all (`isInfixOf` buildReport nov (AppState sampleTransactions sampleBudgets))
                ["SUMMARY FOR Nov 2026", "BUDGETS", "SPENDING BY CATEGORY", "SMART INSIGHTS", "TRANSACTIONS IN Nov 2026"])
  , check  "report file name"          "report-11-2026.txt" (reportFileName nov)
  ]
  where
    isSuffixOf' suffix s = reverse suffix == take (length suffix) (reverse s)

webTests :: [Test]
webTests =
  [ check  "GET request with query"      (Right ("/transactions", [("q", "lunch box"), ("month", "2026-11")]))
           (fmap (\r -> (reqPath r, reqQuery r)) (parseRequest "GET /transactions?q=lunch+box&month=2026-11 HTTP/1.1\r\nHost: x\r\n\r\n"))
  , check  "POST form decoding (UTF-8)"  (Right [("description", "Coffee, with \"Ravi\" \8377")])
           (fmap reqForm (parseRequest (post "/add" "description=Coffee%2C+with+%22Ravi%22+%E2%82%B9")))
  , assert "malformed request rejected"  (isLeft' (parseRequest "NONSENSE\r\n\r\n"))
  , check  "urlEncode / urlDecode round trip" "Rs. 4,800 \8377 & more" (urlDecode (urlEncode "Rs. 4,800 \8377 & more"))
  , check  "HTML escaping stops scripts" "&lt;script&gt;alert(1)&lt;/script&gt;" (escapeHtml "<script>alert(1)</script>")
  , check  "date input converted"        "05-11-2026" (isoDateToDmy "2026-11-05")
  , check  "month input converted"       (Right nov) (parseMonthInput "2026-11")
  , check  "add: redirects"              303 (resStatus (outResponse addOk))
  , check  "add: new state has the transaction" 53 (length (stTransactions (outState addOk)))
  , check  "add: asks to save"           [SaveTransactions] (outEffects addOk)
  , check  "IMMUTABILITY: old state unchanged" 52 (length (stTransactions start))
  , check  "add invalid: form shown again" 200 (resStatus (outResponse addBad))
  , check  "add invalid: nothing changes" (start, []) (outState addBad, outEffects addBad)
  , check  "delete missing ID: nothing changes" (start, []) (outState delBad, outEffects delBad)
  , check  "unknown page is 404"         404 (resStatus (outResponse (route "GET /nope HTTP/1.1\r\n\r\n")))
  , check  "dashboard renders"           200 (resStatus (outResponse (route "GET / HTTP/1.1\r\n\r\n")))
  ]
  where
    start = AppState sampleTransactions sampleBudgets
    post path body = "POST " ++ path ++ " HTTP/1.1\r\nContent-Type: application/x-www-form-urlencoded\r\nContent-Length: "
                     ++ show (length body) ++ "\r\n\r\n" ++ body
    route raw = either error (handle start) (parseRequest raw)
    addOk  = route (post "/add" "type=Expense&date=2026-11-30&amount=250.75&category=Food&description=Coffee")
    addBad = route (post "/add" "type=Expense&date=2026-11-30&amount=-5&category=Food&description=Coffee")
    delBad = route (post "/delete" "id=999")

------------------------------------------------------------------------
-- Runner
------------------------------------------------------------------------

allGroups :: [(String, [Test])]
allGroups =
  [ ("Money",        moneyTests)
  , ("Types",        typesTests)
  , ("Validation",   validationTests)
  , ("Transactions", transactionTests)
  , ("Budget",       budgetTests)
  , ("Analytics",    analyticsTests)
  , ("Insights",     insightTests)
  , ("Storage",      storageTests)
  , ("Render/Report", renderTests)
  , ("Web (pure parts)", webTests)
  ]

-- | Print each group, then a summary. Exit with failure if any test fails
-- (so the result can be checked by scripts).
main :: IO ()
main = do
  results <- mapM runGroup allGroups
  let passed = sum (map fst results)
      failed = sum (map snd results)
  putStrLn (replicate 60 '=')
  putStrLn ("  " ++ show passed ++ " passed, " ++ show failed ++ " failed, "
            ++ show (passed + failed) ++ " total")
  putStrLn (replicate 60 '=')
  if failed == 0 then exitSuccess else exitFailure

runGroup :: (String, [Test]) -> IO (Int, Int)
runGroup (name, tests) = do
  putStrLn ("\n" ++ name)
  mapM_ report tests
  let failures = length [ () | Test _ (Just _) <- tests ]
  pure (length tests - failures, failures)
  where
    report (Test n Nothing)    = putStrLn ("  PASS  " ++ n)
    report (Test n (Just why)) = putStrLn ("  FAIL  " ++ n ++ "\n          " ++ why)
