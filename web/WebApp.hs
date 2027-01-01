-- |
-- Module      : WebApp
-- Description : The whole web application as ONE pure function.
--
--     handle :: AppState -> Request -> Outcome
--
-- Given the current state and a browser request, 'handle' decides the
-- response, the NEW state, and which files must be saved. It performs
-- no IO itself: saving is described as data ('Effect') and carried out
-- by the server. This is the same "functional core, imperative shell"
-- idea as the command-line program, and it is why every route can be
-- tested without starting a server.
module WebApp
  ( Effect (..)
  , Outcome (..)
  , handle
  , currentMonth
  , isoDateToDmy
  , parseMonthInput
  ) where

import Control.Applicative ((<|>))
import Data.Maybe          (mapMaybe)

import Html
import Http
import Pages
import Types
import Validation
import Transactions (nextId, addTransaction, deleteTransaction, applyFilter, latestMonth, latestFirst)
import Budget       (setBudget, removeBudget, copyBudgets, checkNewExpense, budgetsForMonth)
import Report       (buildReport, reportFileName)
import Storage      (reportsDir)

------------------------------------------------------------------------
-- Results of handling a request
------------------------------------------------------------------------

-- | Something the server must do after answering. Described as DATA,
-- so 'handle' stays pure.
data Effect
  = SaveTransactions
  | SaveBudgets
  | WriteReport FilePath String
  deriving (Show, Eq)

data Outcome = Outcome
  { outResponse :: Response
  , outState    :: AppState     -- ^ unchanged for pages that only read
  , outEffects  :: [Effect]
  } deriving (Show, Eq)

-- | A read-only answer: same state, nothing to save.
answer :: AppState -> Response -> Outcome
answer st r = Outcome r st []

page :: Html -> Response
page = htmlResponse . renderHtml

------------------------------------------------------------------------
-- Routing
------------------------------------------------------------------------

-- | PATTERN MATCHING on (method, path) is the router.
handle :: AppState -> Request -> Outcome
handle st req = case (reqMethod req, reqPath req) of
  (GET,  "/")              -> answer st (page (dashboardPage flashes (monthFrom query) st))
  (GET,  "/transactions")  -> answer st (transactionsRoute st req)
  (GET,  "/add")           -> answer st (page (addPage flashes emptyAddForm))
  (POST, "/add")           -> addRoute st (reqForm req)
  (POST, "/delete")        -> deleteRoute st (reqForm req)
  (GET,  "/budgets")       -> answer st (page (budgetsPage flashes (budgetMonth' query) st))
  (POST, "/budgets/set")   -> setBudgetRoute st (reqForm req)
  (POST, "/budgets/remove")-> removeBudgetRoute st (reqForm req)
  (POST, "/budgets/copy")  -> copyBudgetsRoute st (reqForm req)
  (GET,  "/insights")      -> answer st (page (insightsPage flashes (monthFrom query) st))
  (GET,  "/report")        -> reportRoute st query
  _                        -> answer st (notFound (renderHtml notFoundPage))
  where
    query   = reqQuery req
    flashes = flashFrom query
    -- A month typed in the URL, else the latest month with data.
    monthFrom q = either (const Nothing) Just (parseMonthInput (param "month" q)) <|> currentMonth st
    -- The budgets page always needs a month: fall back to the first
    -- month of data's year if there is no data at all.
    budgetMonth' q = maybe (YearMonth 2026 1) id (monthFrom q)

------------------------------------------------------------------------
-- Months and dates from browser inputs
------------------------------------------------------------------------

-- | "The current month": latest month with transactions, otherwise the
-- latest month with a budget ('<|>' takes the first Just).
currentMonth :: AppState -> Maybe YearMonth
currentMonth st = latestMonth (stTransactions st) <|> latestBudget
  where
    latestBudget = case map budgetMonth (stBudgets st) of
      []     -> Nothing
      months -> Just (maximum months)

-- | An <input type="date"> sends YYYY-MM-DD; our parser wants
-- DD-MM-YYYY. Anything else is passed through unchanged, so the
-- validator still reports it properly.
isoDateToDmy :: String -> String
isoDateToDmy s = case splitOn '-' (trim s) of
  [y, m, d] | length y == 4 -> d ++ "-" ++ m ++ "-" ++ y
  _                         -> s

-- | Accepts both "2026-11" (from <input type="month">) and "11-2026".
parseMonthInput :: String -> Either String YearMonth
parseMonthInput s = case splitOn '-' (trim s) of
  [y, m] | length y == 4 -> parseYearMonth (m ++ "-" ++ y)
  _                      -> parseYearMonth s

------------------------------------------------------------------------
-- Messages carried across a redirect
------------------------------------------------------------------------

-- | After a POST we redirect, so the message travels in the URL.
withFlash :: String -> FlashKind -> String -> String
withFlash path kind msg =
  path ++ (if '?' `elem` path then "&" else "?") ++ "flash=" ++ kindCode kind ++ "&msg=" ++ urlEncode msg
  where
    kindCode FlashOk    = "ok"
    kindCode FlashWarn  = "warn"
    kindCode FlashError = "error"

flashFrom :: [(String, String)] -> [Flash]
flashFrom q = case (param "flash" q, param "msg" q) of
  (_, "")       -> []
  ("ok", msg)   -> [Flash FlashOk msg]
  ("warn", msg) -> [Flash FlashWarn msg]
  (_, msg)      -> [Flash FlashError msg]

------------------------------------------------------------------------
-- Transactions
------------------------------------------------------------------------

-- | Turn the search form into a 'Filter'. Each box that is filled in
-- and valid contributes one filter; 'mapMaybe' drops the rest.
transactionsRoute :: AppState -> Request -> Response
transactionsRoute st req = page (transactionsPage flashes sf results)
  where
    q  = reqQuery req
    sf = SearchForm (param "q" q) (param "category" q) (param "type" q) (param "month" q)
    toMaybe = either (const Nothing) Just
    filters = mapMaybe id
      [ if null (trim (sfKeyword sf)) then Nothing else Just (ByKeyword (sfKeyword sf))
      , ByCategory <$> toMaybe (parseCategory (sfCategory sf))
      , ByType     <$> toMaybe (parseTxType (sfType sf))
      , ByMonth    <$> toMaybe (parseMonthInput (sfMonth sf))
      ]
    results = latestFirst (applyFilter (AllOf filters) (stTransactions st))
    flashes = flashFrom q

-- | Validate with the SAME 'buildTransaction' as the CLI and CSV loader.
addRoute :: AppState -> [(String, String)] -> Outcome
addRoute st form =
  case buildTransaction (nextId txs) (isoDateToDmy (afDate af)) (afAmount af)
                        (afType af) (afCategory af) (afDesc af) of
    Left err ->
      -- Show the form again, with the user's values and the reason.
      answer st (page (addPage [Flash FlashError err] af))
    Right tx ->
      let st'     = st { stTransactions = addTransaction tx txs }
          saved   = "Transaction " ++ show (txId tx) ++ " saved."
          target  = "/?month=" ++ isoMonth (toYearMonth (txDate tx))
          location = case checkNewExpense tx (stBudgets st') (stTransactions st') of
            Just warning -> withFlash target FlashWarn (saved ++ " " ++ warning)
            Nothing      -> withFlash target FlashOk saved
      in  Outcome (redirect location) st' [SaveTransactions]
  where
    txs = stTransactions st
    af  = AddForm (param "type" form) (param "date" form) (param "amount" form)
                  (param "category" form) (param "description" form)

deleteRoute :: AppState -> [(String, String)] -> Outcome
deleteRoute st form =
  case parseInt (param "id" form) >>= \i -> deleteTransaction i (stTransactions st) of
    Left err -> answer st (redirect (withFlash "/transactions" FlashError err))
    Right (deleted, remaining) ->
      Outcome (redirect (withFlash "/transactions" FlashOk
                 ("Deleted transaction " ++ show (txId deleted) ++ ": " ++ txDescription deleted)))
              st { stTransactions = remaining }
              [SaveTransactions]

------------------------------------------------------------------------
-- Budgets
------------------------------------------------------------------------

budgetsUrl :: String -> String
budgetsUrl monthCode = case parseMonthInput monthCode of
  Right ym -> "/budgets?month=" ++ isoMonth ym
  Left _   -> "/budgets"

setBudgetRoute :: AppState -> [(String, String)] -> Outcome
setBudgetRoute st form =
  case buildBudget (param "month" form) (param "category" form) (param "limit" form) of
    Left err -> answer st (redirect (withFlash back FlashError err))
    Right b  -> Outcome
      (redirect (withFlash back FlashOk ("Budget saved: " ++ show (budgetCategory b) ++ " "
                                        ++ "for " ++ formatYearMonth (budgetMonth b) ++ ".")))
      st { stBudgets = setBudget b (stBudgets st) }
      [SaveBudgets]
  where
    back = budgetsUrl (param "month" form)

removeBudgetRoute :: AppState -> [(String, String)] -> Outcome
removeBudgetRoute st form =
  case removeAndReport of
    Left err -> answer st (redirect (withFlash back FlashError err))
    Right (bs, msg) -> Outcome (redirect (withFlash back FlashOk msg)) st { stBudgets = bs } [SaveBudgets]
  where
    back = budgetsUrl (param "month" form)
    -- The Either monad: parse the month, parse the category, remove.
    removeAndReport = do
      ym <- parseMonthInput (param "month" form)
      c  <- parseCategory (param "category" form)
      bs <- removeBudget ym c (stBudgets st)
      pure (bs, "Removed the " ++ show c ++ " budget for " ++ formatYearMonth ym ++ ".")

copyBudgetsRoute :: AppState -> [(String, String)] -> Outcome
copyBudgetsRoute st form =
  case copied of
    Left err -> answer st (redirect (withFlash back FlashError err))
    Right (bs, n) -> Outcome (redirect (withFlash back FlashOk ("Copied " ++ show n ++ " budgets.")))
                             st { stBudgets = bs } [SaveBudgets]
  where
    back = budgetsUrl (param "to" form)
    copied = do
      from <- parseMonthInput (param "from" form)
      to   <- parseMonthInput (param "to" form)
      bs   <- copyBudgets from to (stBudgets st)
      pure (bs, length (budgetsForMonth to bs))

------------------------------------------------------------------------
-- Report download
------------------------------------------------------------------------

-- | The same report text as menu option 10, downloaded by the browser
-- AND saved in the reports folder.
reportRoute :: AppState -> [(String, String)] -> Outcome
reportRoute st q =
  case either (const Nothing) Just (parseMonthInput (param "month" q)) <|> currentMonth st of
    Nothing -> answer st (redirect (withFlash "/" FlashError "There is no data to report yet."))
    Just ym ->
      let body = buildReport ym st
          name = reportFileName ym
      in  Outcome (textDownload name body) st [WriteReport (reportsDir ++ "/" ++ name) body]
