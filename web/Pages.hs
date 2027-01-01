-- |
-- Module      : Pages
-- Description : Every web page, built as a PURE function of the data.
--
-- Each page is a function  data -> Html . It reads the application
-- state and returns markup; it cannot change anything. The numbers on
-- the pages come from exactly the same core functions as the command
-- line version (Analytics, Budget, Insights), so both always agree.
module Pages
  ( -- * Page inputs
    Flash (..)
  , FlashKind (..)
  , AddForm (..)
  , emptyAddForm
  , SearchForm (..)
    -- * Pages
  , dashboardPage
  , transactionsPage
  , addPage
  , budgetsPage
  , insightsPage
  , notFoundPage
    -- * Helpers shared with the routes
  , isoMonth
  ) where

import Html
import Money
import Types
import Transactions (inMonth, latestFirst)
import Analytics    (financialSummary, categoryShares, monthlySummaries, signedAmount,
                     totalIncome, totalExpenses)
import Budget       (budgetReport, totalBudgeted)
import Insights     (generateInsights, historicalComparison, describeInsight)
import Render       (showChange)

------------------------------------------------------------------------
-- Inputs to pages
------------------------------------------------------------------------

data FlashKind = FlashOk | FlashWarn | FlashError
  deriving (Show, Eq)

-- | A one-line message shown at the top of a page.
data Flash = Flash FlashKind String
  deriving (Show, Eq)

-- | What the user typed into the Add form, kept so that a rejected
-- form is shown again with their values still in it.
data AddForm = AddForm
  { afType     :: String
  , afDate     :: String      -- ^ as the browser sends it: YYYY-MM-DD
  , afAmount   :: String
  , afCategory :: String
  , afDesc     :: String
  } deriving (Show, Eq)

emptyAddForm :: AddForm
emptyAddForm = AddForm "Expense" "" "" "Food" ""

-- | The search filters, as typed (empty = not used).
data SearchForm = SearchForm
  { sfKeyword  :: String
  , sfCategory :: String
  , sfType     :: String
  , sfMonth    :: String
  } deriving (Show, Eq)

------------------------------------------------------------------------
-- Layout
------------------------------------------------------------------------

-- | The frame around every page: navigation, messages, content.
layout :: String -> String -> [Flash] -> [Html] -> Html
layout active title flashes content =
  raw "<!doctype html>"
    <> tag "html" [("lang", "en")]
         [ tag "head" []
             [ voidTag "meta" [("charset", "utf-8")]
             , voidTag "meta" [("name", "viewport"), ("content", "width=device-width, initial-scale=1")]
             , tag "title" [] [text (title ++ " - Smart Expense Tracker")]
             , tag "style" [] [raw css]
             ]
         , tag "body" []
             [ tag "header" [("class", "top")]
                 [ tag "span" [("class", "brand")] [text "Smart Expense Tracker"]
                 , tag "nav" [] [ navLink path label | (path, label) <- navItems ]
                 ]
             , tag "main" [] (map flashBox flashes ++ content)
             ]
         ]
  where
    navItems = [ ("/", "Dashboard"), ("/transactions", "Transactions"), ("/add", "Add")
               , ("/budgets", "Budgets"), ("/insights", "Insights") ]
    navLink path label =
      tag "a" ([("href", path)] ++ [ ("class", "active") | path == active ]) [text label]

-- | PATTERN MATCHING picks the colour class for each kind of message.
flashBox :: Flash -> Html
flashBox (Flash kind msg) = tag "div" [("class", "flash " ++ cls kind)] [text msg]
  where
    cls FlashOk    = "ok"
    cls FlashWarn  = "warn"
    cls FlashError = "error"

------------------------------------------------------------------------
-- Small building blocks
------------------------------------------------------------------------

card :: String -> [Html] -> Html
card title body = tag "section" [("class", "card")] (tag "h2" [] [text title] : body)

kpi :: String -> String -> String -> String -> Html
kpi label value sub cls =
  tag "div" [("class", "card kpi")]
    [ tag "div" [("class", "label")] [text label]
    , tag "div" [("class", "value " ++ cls)] [text value]
    , tag "div" [("class", "sub")] [text sub]
    ]

-- | "2026-11", the format of an <input type="month">.
isoMonth :: YearMonth -> String
isoMonth (YearMonth y m) = show y ++ "-" ++ (if m < 10 then "0" else "") ++ show m

-- | A small GET form that switches the month shown on a page.
monthPicker :: String -> YearMonth -> Html
monthPicker action ym =
  tag "form" [("class", "inline"), ("method", "get"), ("action", action)]
    [ voidTag "input" [("type", "month"), ("name", "month"), ("value", isoMonth ym)]
    , tag "button" [("class", "btn secondary")] [text "Show"]
    ]

-- | A horizontal bar; the width is a percentage, the class its colour.
meter :: Integer -> String -> Html
meter pct cls =
  tag "div" [("class", "bar")]
    [ tag "span" [("class", cls), ("style", "width:" ++ show (max 0 (min 100 pct)) ++ "%")] [] ]

typePill :: TxType -> Html
typePill Income  = tag "span" [("class", "pill income")]  [text "Income"]
typePill Expense = tag "span" [("class", "pill expense")] [text "Expense"]

noDataBox :: String -> Html
noDataBox msg = tag "div" [("class", "card empty")]
  [ tag "p" [] [text msg]
  , tag "a" [("class", "btn"), ("href", "/add")] [text "Add a transaction"] ]

------------------------------------------------------------------------
-- Dashboard
------------------------------------------------------------------------

dashboardPage :: [Flash] -> Maybe YearMonth -> AppState -> Html
dashboardPage flashes Nothing _ =
  layout "/" "Dashboard" flashes
    [ tag "div" [("class", "head")] [tag "h1" [] [text "Dashboard"]]
    , noDataBox "No transactions yet. Add your first one to see your dashboard." ]
dashboardPage flashes (Just ym) st =
  layout "/" "Dashboard" flashes
    [ tag "div" [("class", "head")]
        [ tag "h1" [] [text ("Dashboard - " ++ formatYearMonth ym)]
        , tag "div" [("class", "actions")]
            [ monthPicker "/" ym
            , tag "a" [("class", "btn secondary"), ("href", "/report?month=" ++ formatMonthCode ym)]
                [text "Download report"]
            , tag "a" [("class", "btn"), ("href", "/add")] [text "+ Add transaction"]
            ]
        ]
    , tag "div" [("class", "kpis")]
        [ kpi "Income" (formatMoney (fsIncome fs)) ("All time " ++ formatMoney (fsIncome allFs)) "good"
        , kpi "Expenses" (formatMoney (fsExpenses fs)) ("All time " ++ formatMoney (fsExpenses allFs)) ""
        , kpi "Balance" (formatMoney (fsBalance fs)) ("All time " ++ formatMoney (fsBalance allFs))
              (if isPositive (fsBalance fs) || fsBalance fs == zeroMoney then "good" else "bad")
        , kpi "Savings rate" (maybe "n/a" (\p -> show p ++ "%") (fsSavingsPct fs))
              "Target 20% of income" (savingsClass (fsSavingsPct fs))
        ]
    , tag "div" [("class", "grid2")]
        [ card "Spending by category" [categoryBars (categoryShares monthTxs)]
        , card "Budgets this month"
            [ budgetMeters (budgetReport ym (stBudgets st) txs)
            , tag "a" [("class", "more"), ("href", "/budgets?month=" ++ isoMonth ym)] [text "Manage budgets"] ]
        ]
    , card "Income and expenses by month" [monthChart (lastN 6 (monthlySummaries txs))]
    , tag "div" [("class", "grid2")]
        [ card "Top insights"
            [ insightList (take 4 (generateInsights ym (stBudgets st) txs))
            , tag "a" [("class", "more"), ("href", "/insights?month=" ++ isoMonth ym)] [text "All insights"] ]
        , card "Recent transactions"
            [ txTable False (take 6 (latestFirst txs))
            , tag "a" [("class", "more"), ("href", "/transactions")] [text "All transactions"] ]
        ]
    ]
  where
    txs      = stTransactions st
    monthTxs = inMonth ym txs
    fs       = financialSummary monthTxs
    allFs    = financialSummary txs
    lastN n xs = drop (length xs - n) xs

-- | GUARDS choose the colour of the savings figure.
savingsClass :: Maybe Integer -> String
savingsClass Nothing = ""
savingsClass (Just p)
  | p < 0     = "bad"
  | p < 20    = "warnc"
  | otherwise = "good"

-- | One row per category: name, bar, amount and share.
-- Bars are scaled to the largest category so differences are visible.
categoryBars :: [(Category, Money, Integer)] -> Html
categoryBars []     = tag "p" [("class", "muted")] [text "No expenses this month."]
categoryBars shares = mconcat
  [ tag "div" [("class", "row")]
      [ tag "span" [] [text (show c)]
      , meter (share * 100 `div` biggest) "accent"
      , tag "span" [("class", "amt")] [text (formatMoney m ++ "  ·  " ++ show share ++ "%")]
      ]
  | (c, m, share) <- shares ]
  where
    biggest = max 1 (maximum [ s | (_, _, s) <- shares ])

-- | Budget meters. Each status says in WORDS what its colour means.
budgetMeters :: [BudgetLine] -> Html
budgetMeters lns = case [ (blCategory l, s) | l <- lns, Just _ <- [blLimit l], let s = blStatus l ] of
  []    -> tag "p" [("class", "muted")] [text "No budgets set for this month."]
  items -> mconcat [ budgetRow c s | (c, s) <- items ]

budgetRow :: Category -> BudgetStatus -> Html
budgetRow c status = case status of
  WithinBudget p left -> row p "ok"   (show p ++ "% used, " ++ formatMoney left ++ " left")
  NearLimit p left    -> row p "warn" ("Warning: " ++ show p ++ "%, " ++ formatMoney left ++ " left")
  OverBudget p over   -> row p "over" ("Over by " ++ formatMoney over)
  NoBudgetSet         -> mempty
  where
    row p cls label = tag "div" [("class", "row")]
      [ tag "span" [] [text (show c)], meter p cls, tag "span" [("class", "amt small")] [text label] ]

-- | Grouped bars drawn as inline SVG (two bars per month).
monthChart :: [MonthSummary] -> Html
monthChart [] = tag "p" [("class", "muted")] [text "No data yet."]
monthChart mss =
  raw ("<svg viewBox='0 0 1040 262' role='img' aria-label='Income and expenses by month' class='chart'>"
       ++ legend ++ concat (zipWith group [0 ..] mss)
       ++ "<line x1='16' y1='230' x2='1024' y2='230' stroke='#CFCAE0'/></svg>")
  where
    biggest = max 1 (maximum (concat [ [toPaise (msIncome s), toPaise (msExpenses s)] | s <- mss ]))
    n       = length mss
    groupW  = 1008 `div` n
    barW    = min 64 (groupW `div` 3)
    height v = fromIntegral (v * 170 `div` biggest) :: Int
    legend  = "<rect x='16' y='10' width='14' height='14' rx='3' fill='#1B7F4B'/>"
           ++ "<text x='36' y='22' font-size='13' fill='#4A5568'>Income</text>"
           ++ "<rect x='110' y='10' width='14' height='14' rx='3' fill='#5E5086'/>"
           ++ "<text x='130' y='22' font-size='13' fill='#4A5568'>Expenses</text>"
    group :: Int -> MonthSummary -> String
    group i s =
      let cx = 16 + i * groupW + groupW `div` 2
          hi = height (toPaise (msIncome s))
          he = height (toPaise (msExpenses s))
      in  bar (cx - barW - 2) hi "#1B7F4B" ("Income " ++ formatMoney (msIncome s))
          ++ bar (cx + 2) he "#5E5086" ("Expenses " ++ formatMoney (msExpenses s))
          ++ "<text x='" ++ show cx ++ "' y='252' font-size='14' text-anchor='middle' fill='#4A5568'>"
          ++ escapeHtml (formatYearMonth (msMonth s)) ++ "</text>"
    bar x h colour label =
      "<rect x='" ++ show x ++ "' y='" ++ show (230 - h) ++ "' width='" ++ show barW
        ++ "' height='" ++ show h ++ "' rx='4' fill='" ++ colour ++ "'><title>"
        ++ escapeHtml label ++ "</title></rect>"

------------------------------------------------------------------------
-- Insights
------------------------------------------------------------------------

-- | The label and colour class for each kind of insight.
insightTag :: Insight -> (String, String)
insightTag SavingsAdvice{}      = ("SAVINGS", "k-good")
insightTag UnusualTransaction{} = ("UNUSUAL", "k-bad")
insightTag SpendingIncrease{}   = ("TREND", "k-warn")
insightTag ReduceSpending{}     = ("REDUCE", "k-warn")
insightTag FrequentSpending{}   = ("PATTERN", "k-info")
insightTag BudgetSuggestion{}   = ("BUDGET", "k-info")

-- | 'describeInsight' starts with "[TAG] "; the page shows the tag
-- separately, so it is removed here.
withoutTag :: String -> String
withoutTag s = case break (== ']') s of
  ('[' : _, _ : rest) -> dropWhile (== ' ') rest
  _                   -> s

insightList :: [Insight] -> Html
insightList [] = tag "p" [("class", "muted")] [text "No insights - spending looks steady."]
insightList ins = mconcat
  [ tag "div" [("class", "insight " ++ cls)]
      [ tag "span" [("class", "tag")] [text label]
      , text (withoutTag (describeInsight i)) ]
  | i <- ins, let (label, cls) = insightTag i ]

insightsPage :: [Flash] -> Maybe YearMonth -> AppState -> Html
insightsPage flashes Nothing _ =
  layout "/insights" "Insights" flashes [noDataBox "Add some transactions first - there is nothing to analyse yet."]
insightsPage flashes (Just ym) st =
  layout "/insights" "Insights" flashes
    [ tag "div" [("class", "head")]
        [ tag "h1" [] [text ("Smart insights - " ++ formatYearMonth ym)], monthPicker "/insights" ym ]
    , card (show (length ins) ++ " insights") [insightList ins]
    , card "This month compared with the previous 3 months"
        [ comparisonTable (historicalComparison ym (stTransactions st))
        , tag "p" [("class", "muted")]
            [text "Rules: unusual = at least 2x the category's typical expense; trend = more than 20% above the 3-month average; reduce = Food, Entertainment or Shopping taking 25% or more of the month."] ]
    ]
  where
    ins = generateInsights ym (stBudgets st) (stTransactions st)

comparisonTable :: [CategoryComparison] -> Html
comparisonTable [] = tag "p" [("class", "muted")] [text "Not enough history to compare yet."]
comparisonTable ccs =
  tag "table" []
    [ tag "tr" [] [ tag "th" [] [text "Category"], tag "th" [("class", "num")] [text "3-month average"]
                  , tag "th" [("class", "num")] [text "This month"], tag "th" [("class", "num")] [text "Change"] ]
    , mconcat [ tag "tr" []
                  [ tag "td" [] [text (show (ccCategory c))]
                  , tag "td" [("class", "num")] [text (formatMoney (ccFirst c))]
                  , tag "td" [("class", "num")] [text (formatMoney (ccSecond c))]
                  , tag "td" [("class", "num")] [text (showChange (ccChangePct c))] ]
              | c <- ccs ]
    ]

------------------------------------------------------------------------
-- Transactions
------------------------------------------------------------------------

-- | A table of transactions, optionally with a Delete button per row.
txTable :: Bool -> [Transaction] -> Html
txTable _ [] = tag "p" [("class", "muted")] [text "No transactions to show."]
txTable withDelete txs =
  tag "table" []
    [ tag "tr" [] ( [ tag "th" [] [text "ID"], tag "th" [] [text "Date"], tag "th" [] [text "Type"]
                    , tag "th" [] [text "Category"], tag "th" [] [text "Description"]
                    , tag "th" [("class", "num")] [text "Amount"] ]
                    ++ [ tag "th" [] [] | withDelete ] )
    , mconcat (map row txs)
    ]
  where
    row tx = tag "tr" [] $
      [ tag "td" [("class", "muted")] [text (show (txId tx))]
      , tag "td" [("class", "nowrap")] [text (formatDate (txDate tx))]
      , tag "td" [] [typePill (txType tx)]
      , tag "td" [] [text (show (txCategory tx))]
      , tag "td" [] [text (txDescription tx)]
      , tag "td" [("class", "num " ++ (if txType tx == Income then "good" else ""))]
          [text (formatMoney (signedAmount tx))]
      ] ++ [ deleteCell tx | withDelete ]
    deleteCell tx = tag "td" []
      [ tag "form" [ ("method", "post"), ("action", "/delete")
                   , ("onsubmit", "return confirm('Delete transaction " ++ show (txId tx) ++ "?')") ]
          [ voidTag "input" [("type", "hidden"), ("name", "id"), ("value", show (txId tx))]
          , tag "button" [("class", "danger")] [text "Delete"] ] ]

transactionsPage :: [Flash] -> SearchForm -> [Transaction] -> Html
transactionsPage flashes sf results =
  layout "/transactions" "Transactions" flashes
    [ tag "div" [("class", "head")]
        [ tag "h1" [] [text "Transactions"]
        , tag "a" [("class", "btn"), ("href", "/add")] [text "+ Add transaction"] ]
    , tag "section" [("class", "card")]
        [ tag "form" [("class", "inline"), ("method", "get"), ("action", "/transactions")]
            [ voidTag "input" [("type", "search"), ("name", "q"), ("placeholder", "Search description or category"), ("value", sfKeyword sf)]
            , selectBox "category" (sfCategory sf) (("", "All categories") : [ (show c, show c) | c <- allCategories ])
            , selectBox "type" (sfType sf) [("", "Income and expenses"), ("Income", "Income"), ("Expense", "Expenses")]
            , voidTag "input" [("type", "month"), ("name", "month"), ("value", sfMonth sf)]
            , tag "button" [] [text "Filter"]
            , tag "a" [("class", "btn secondary"), ("href", "/transactions")] [text "Clear"]
            ]
        ]
    , tag "section" [("class", "card")]
        [ tag "p" [("class", "muted")]
            [text (show (length results) ++ " transaction(s) · income " ++ formatMoney (totalIncome results)
                   ++ " · expenses " ++ formatMoney (totalExpenses results))]
        , txTable True results ]
    ]

-- | A <select> with one option pre-selected.
selectBox :: String -> String -> [(String, String)] -> Html
selectBox name current options =
  tag "select" [("name", name)]
    [ tag "option" ([("value", v)] ++ [ ("selected", "selected") | v == current ]) [text label]
    | (v, label) <- options ]

------------------------------------------------------------------------
-- Add transaction
------------------------------------------------------------------------

addPage :: [Flash] -> AddForm -> Html
addPage flashes af =
  layout "/add" "Add transaction" flashes
    [ tag "div" [("class", "head")] [tag "h1" [] [text "Add a transaction"]]
    , tag "section" [("class", "card narrow")]
        [ tag "form" [("method", "post"), ("action", "/add")]
            [ tag "div" [("class", "form-grid")]
                [ field "Type"
                    (selectBox "type" (afType af) [("Expense", "Expense"), ("Income", "Income")])
                , field "Date"
                    (voidTag "input" [("type", "date"), ("name", "date"), ("value", afDate af), ("required", "required")])
                , field "Amount (Rs.)"
                    (voidTag "input" [ ("type", "number"), ("name", "amount"), ("step", "0.01"), ("min", "0.01")
                                     , ("placeholder", "1250.50"), ("value", afAmount af), ("required", "required") ])
                , field "Category" categorySelect
                ]
            , field "Description"
                (voidTag "input" [ ("type", "text"), ("name", "description"), ("maxlength", "60")
                                 , ("placeholder", "e.g. Weekly groceries"), ("value", afDesc af), ("required", "required") ])
            , tag "p" [("class", "muted")]
                [text "Income may use Salary, Freelance or Other. Every field is checked again by the same Haskell validation as the command-line version."]
            , tag "button" [] [text "Save transaction"]
            ]
        ]
    ]
  where
    field label control = tag "div" [("class", "field")] [tag "label" [] [text label], control]
    categorySelect =
      tag "select" [("name", "category")]
        [ tag "optgroup" [("label", "Expense categories")] (map option (categoriesFor Expense))
        , tag "optgroup" [("label", "Income categories")]
            (map option [ c | c <- categoriesFor Income, c `notElem` categoriesFor Expense ])
        ]
    option c = tag "option" ([("value", show c)] ++ [ ("selected", "selected") | show c == afCategory af ])
                 [text (show c)]

------------------------------------------------------------------------
-- Budgets
------------------------------------------------------------------------

budgetsPage :: [Flash] -> YearMonth -> AppState -> Html
budgetsPage flashes ym st =
  layout "/budgets" "Budgets" flashes
    [ tag "div" [("class", "head")]
        [ tag "h1" [] [text ("Budgets - " ++ formatYearMonth ym)], monthPicker "/budgets" ym ]
    , card ("Total budgeted: " ++ formatMoney (totalBudgeted ym (stBudgets st)))
        [ budgetTable ]
    , tag "div" [("class", "grid2")]
        [ card "Set or update a budget"
            [ tag "form" [("class", "inline"), ("method", "post"), ("action", "/budgets/set")]
                [ hidden "month" (formatMonthCode ym)
                , selectBox "category" "Food" [ (show c, show c) | c <- categoriesFor Expense ]
                , voidTag "input" [ ("type", "number"), ("name", "limit"), ("step", "0.01"), ("min", "0.01")
                                  , ("placeholder", "Monthly limit"), ("required", "required") ]
                , tag "button" [] [text "Save budget"] ] ]
        , card "Copy budgets"
            [ tag "p" [("class", "muted")]
                [text ("Copy every budget from " ++ formatYearMonth (prevMonth ym) ++ " into " ++ formatYearMonth ym ++ ".")]
            , tag "form" [("method", "post"), ("action", "/budgets/copy")]
                [ hidden "from" (formatMonthCode (prevMonth ym))
                , hidden "to" (formatMonthCode ym)
                , tag "button" [("class", "btn secondary")] [text "Copy from previous month"] ] ]
        ]
    ]
  where
    lns = budgetReport ym (stBudgets st) (stTransactions st)
    hidden name value = voidTag "input" [("type", "hidden"), ("name", name), ("value", value)]
    budgetTable
      | null lns  = tag "p" [("class", "muted")] [text "No budgets or expenses for this month yet."]
      | otherwise = tag "table" []
          [ tag "tr" [] [ tag "th" [] [text "Category"], tag "th" [("class", "num")] [text "Limit"]
                        , tag "th" [("class", "num")] [text "Spent"], tag "th" [] [text "Status"], tag "th" [] [] ]
          , mconcat (map row lns) ]
    row l = tag "tr" []
      [ tag "td" [] [text (show (blCategory l))]
      , tag "td" [("class", "num")] [text (maybe "-" formatMoney (blLimit l))]
      , tag "td" [("class", "num")] [text (formatMoney (blSpent l))]
      , tag "td" [("class", "status")] [statusCell (blStatus l)]
      , tag "td" [] [ removeButton l | Just _ <- [blLimit l] ]
      ]
    removeButton l =
      tag "form" [("method", "post"), ("action", "/budgets/remove")]
        [ hidden "month" (formatMonthCode ym), hidden "category" (show (blCategory l))
        , tag "button" [("class", "danger")] [text "Remove"] ]

-- | PATTERN MATCHING: every status gets a meter AND words.
statusCell :: BudgetStatus -> Html
statusCell NoBudgetSet            = tag "span" [("class", "muted")] [text "No budget set"]
statusCell (WithinBudget p left)  = meter p "ok"   <> tag "span" [("class", "small")] [text (show p ++ "% used · " ++ formatMoney left ++ " left")]
statusCell (NearLimit p left)     = meter p "warn" <> tag "span" [("class", "small")] [text ("Warning: " ++ show p ++ "% used · " ++ formatMoney left ++ " left")]
statusCell (OverBudget p over)    = meter p "over" <> tag "span" [("class", "small")] [text ("Exceeded: " ++ show p ++ "% · over by " ++ formatMoney over)]

------------------------------------------------------------------------
-- Not found
------------------------------------------------------------------------

notFoundPage :: Html
notFoundPage = layout "" "Not found" []
  [ tag "div" [("class", "card empty")]
      [ tag "h1" [] [text "Page not found"], tag "a" [("class", "btn"), ("href", "/")] [text "Back to the dashboard"] ] ]

------------------------------------------------------------------------
-- Style sheet
------------------------------------------------------------------------

css :: String
css = concat
  [ "*{box-sizing:border-box}"
  , "body{margin:0;font-family:'Segoe UI',Inter,system-ui,sans-serif;background:#F7F6F2;color:#14213D}"
  , ".top{background:#14213D;color:#F7F6F2;padding:0 32px;display:flex;align-items:center;gap:32px;min-height:64px;flex-wrap:wrap}"
  , ".brand{font-weight:700;font-size:18px}"
  , ".top nav{display:flex;gap:4px;flex-wrap:wrap}"
  , ".top nav a{color:#C9C3E0;text-decoration:none;padding:8px 14px;border-radius:8px;font-size:15px}"
  , ".top nav a.active,.top nav a:hover{background:#2A3A5E;color:#FFFFFF}"
  , "main{max-width:1200px;margin:0 auto;padding:28px 32px 64px}"
  , ".head{display:flex;justify-content:space-between;align-items:center;gap:16px;flex-wrap:wrap;margin-bottom:20px}"
  , ".actions{display:flex;gap:8px;flex-wrap:wrap;align-items:center}"
  , "h1{font-size:28px;margin:0}h2{font-size:16px;margin:0 0 14px;color:#4A5568;text-transform:uppercase;letter-spacing:.05em}"
  , ".kpis{display:grid;grid-template-columns:repeat(4,1fr);gap:16px;margin-bottom:20px}"
  , ".card{background:#FDFCFA;border:1px solid #DDD9E8;border-radius:14px;padding:20px;margin-bottom:20px}"
  , ".grid2 .card,.kpis .card{margin-bottom:0}"
  , ".narrow{max-width:760px}"
  , ".kpi .label{font-size:13px;color:#4A5568;text-transform:uppercase;letter-spacing:.05em}"
  , ".kpi .value{font-size:28px;font-weight:700;margin-top:6px}"
  , ".kpi .sub{font-size:13px;color:#4A5568;margin-top:4px}"
  , ".good{color:#1B7F4B}.bad{color:#B3261E}.warnc{color:#9A6400}"
  , ".grid2{display:grid;grid-template-columns:1fr 1fr;gap:20px;margin-bottom:20px}"
  , ".row{display:grid;grid-template-columns:110px 1fr 200px;align-items:center;gap:12px;margin:10px 0;font-size:14px}"
  , ".bar{height:10px;background:#ECEAF3;border-radius:6px;overflow:hidden;min-width:80px}"
  , ".bar span{display:block;height:100%;border-radius:6px}"
  , ".bar .accent{background:#5E5086}.bar .ok{background:#1B7F4B}.bar .warn{background:#C98A12}.bar .over{background:#B3261E}"
  , ".amt{text-align:right;font-variant-numeric:tabular-nums}.small{font-size:12px;color:#4A5568}"
  , "td.status{min-width:220px}td.status .bar{margin-bottom:4px}"
  , ".more{display:inline-block;margin-top:12px;font-size:14px;color:#5E5086;font-weight:600;text-decoration:none}"
  , "table{width:100%;border-collapse:collapse;font-size:14px}"
  , "th{text-align:left;color:#4A5568;font-weight:600;border-bottom:2px solid #DDD9E8;padding:8px}"
  , "td{padding:8px;border-bottom:1px solid #ECEAF3;vertical-align:middle}"
  , "td.num,th.num{text-align:right;font-variant-numeric:tabular-nums;white-space:nowrap}"
  , ".pill{display:inline-block;padding:2px 10px;border-radius:999px;font-size:12px;font-weight:600}"
  , ".pill.income{background:#E3F2EA;color:#145C37}.pill.expense{background:#F6E7E6;color:#8A231C}"
  , ".flash{padding:12px 16px;border-radius:10px;margin-bottom:16px;font-size:14px}"
  , ".flash.ok{background:#E3F2EA;color:#145C37}.flash.warn{background:#FCF1DC;color:#6E4A08}.flash.error{background:#F6E7E6;color:#8A231C}"
  , "form.inline{display:flex;gap:8px;align-items:center;flex-wrap:wrap}"
  , "input,select{font:inherit;font-size:14px;padding:8px 10px;border:1px solid #CFCAE0;border-radius:8px;background:#FFFFFF;color:#14213D}"
  , "button,.btn{font:inherit;font-size:14px;padding:8px 16px;border:0;border-radius:8px;background:#5E5086;color:#FFFFFF;cursor:pointer;text-decoration:none;display:inline-block}"
  , ".btn.secondary{background:#ECEAF3;color:#14213D}"
  , "button.danger{background:transparent;color:#B3261E;padding:4px 8px}"
  , ".form-grid{display:grid;grid-template-columns:1fr 1fr;gap:16px;margin-bottom:16px}"
  , ".field{margin-bottom:16px}.form-grid .field{margin-bottom:0}"
  , "label{display:block;font-size:13px;font-weight:600;margin-bottom:6px;color:#4A5568}"
  , ".field input,.field select{width:100%}"
  , ".insight{border-left:4px solid #5E5086;padding:10px 14px;margin:10px 0;background:#F4F2F9;border-radius:6px;font-size:14px;line-height:1.45}"
  , ".insight.k-good{border-color:#1B7F4B}.insight.k-bad{border-color:#B3261E}.insight.k-warn{border-color:#C98A12}"
  , ".tag{font-size:11px;font-weight:700;letter-spacing:.06em;color:#4A5568;display:block;margin-bottom:4px}"
  , ".muted{color:#4A5568;font-size:13px}.nowrap{white-space:nowrap}"
  , ".empty{text-align:center;padding:48px}"
  , ".chart{width:100%;height:auto;display:block}"
  , "@media(max-width:860px){.kpis{grid-template-columns:1fr 1fr}.grid2,.form-grid{grid-template-columns:1fr}.row{grid-template-columns:90px 1fr}.row .amt{grid-column:1/-1;text-align:left}}"
  ]
