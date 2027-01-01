-- |
-- Module      : Storage
-- Description : CSV parsing/rendering (pure) and file input/output (IO).
--
-- This module is split into two clearly separated halves:
--
--   1. PURE: turning CSV text into values and values into CSV text.
--      These functions never touch the disk, so they can be tested
--      with plain strings.
--
--   2. IO: reading and writing files. These functions are small; they
--      read text, hand it to the pure half, and report problems.
--
-- Robustness rules:
--   * a missing file is not an error: the program starts empty;
--   * a malformed row is skipped with a warning naming its line number;
--   * a duplicate transaction ID is skipped with a warning;
--   * Windows line endings and an Excel byte-order mark are tolerated;
--   * every IO exception is caught and turned into an 'Either' message,
--     so storage problems can never crash the program.
module Storage
  ( -- * File locations
    dataDir
  , reportsDir
  , transactionsFile
  , budgetsFile
    -- * Pure CSV handling
  , LoadResult (..)
  , parseCsvLine
  , escapeField
  , renderCsvRow
  , parseTransactionsCsv
  , renderTransactionsCsv
  , parseBudgetsCsv
  , renderBudgetsCsv
    -- * IO
  , loadTransactions
  , saveTransactions
  , loadBudgets
  , saveBudgets
  , saveTextFile
  , readTextFile
  ) where

import Control.Exception (IOException, evaluate, try)
import Data.List         (intercalate, isPrefixOf, sortOn)
import qualified Data.Set as Set
import System.Directory  (createDirectoryIfMissing, doesFileExist, renameFile)
import System.IO

import Money
import Types
import Validation   (buildTransaction, buildBudget, parseInt, lowerCase, trim)
import Transactions (sortByDate)
import Budget       (setBudget)

------------------------------------------------------------------------
-- File locations (relative to the folder the program is started from)
------------------------------------------------------------------------

dataDir, reportsDir, transactionsFile, budgetsFile :: FilePath
dataDir          = "data"
reportsDir       = "reports"
transactionsFile = dataDir ++ "/transactions.csv"
budgetsFile      = dataDir ++ "/budgets.csv"

transactionsHeader, budgetsHeader :: [String]
transactionsHeader = ["id", "date", "amount", "type", "category", "description"]
budgetsHeader      = ["month", "category", "limit"]

------------------------------------------------------------------------
-- PURE PART 1: a single CSV line
------------------------------------------------------------------------

-- | Split one CSV line into fields, following the usual CSV rules:
--
--   * fields are separated by commas;
--   * a field may be wrapped in double quotes, and may then contain
--     commas;
--   * inside quotes, a doubled quote "" stands for one quote character.
--
-- >>> parseCsvLine "7,05-11-2026,450.00,Expense,Food,\"Lunch, with \"\"Ravi\"\"\""
-- Right ["7","05-11-2026","450.00","Expense","Food","Lunch, with \"Ravi\""]
--
-- MUTUAL RECURSION: 'fields' reads one field and calls itself for the
-- rest of the line; quoted fields are read by the recursive 'quoted'.
-- The EITHER MONAD stops at the first malformed field.
parseCsvLine :: String -> Either String [String]
parseCsvLine = fields
  where
    -- Read one field, then decide what follows it.
    fields :: String -> Either String [String]
    fields s = do
      (field, rest) <- oneField s
      case rest of
        []           -> pure [field]                 -- end of line: done
        (',' : more) -> (field :) <$> fields more    -- another field follows
        (c : _)      -> Left ("unexpected character '" ++ [c] ++ "' after a closing quote")

    oneField :: String -> Either String (String, String)
    oneField ('"' : s) = quoted s ""
    oneField s         = Right (break (== ',') s)

    -- Read characters up to the closing quote. The accumulator 'acc'
    -- collects characters in reverse (prepending is O(1)); it is
    -- reversed once at the end.
    quoted :: String -> String -> Either String (String, String)
    quoted ('"' : '"' : s) acc = quoted s ('"' : acc)    -- escaped quote
    quoted ('"' : s)       acc = Right (reverse acc, s)  -- closing quote
    quoted (c : s)         acc = quoted s (c : acc)      -- ordinary character
    quoted []              _   = Left "a quoted field is never closed"

-- | Quote a field only when necessary (commas, quotes, line breaks or
-- surrounding spaces), doubling any quote characters inside it.
escapeField :: String -> String
escapeField f
  | needsQuotes = "\"" ++ concatMap escapeChar f ++ "\""
  | otherwise   = f
  where
    needsQuotes = any (`elem` ",\"\r\n") f || trim f /= f
    escapeChar '"' = "\"\""
    escapeChar c   = [c]

-- | Join fields into one CSV line.
renderCsvRow :: [String] -> String
renderCsvRow = intercalate "," . map escapeField

------------------------------------------------------------------------
-- PURE PART 2: whole files
------------------------------------------------------------------------

-- | The result of loading a file: the values that were read
-- successfully, plus human-readable warnings about anything skipped.
data LoadResult a = LoadResult
  { loaded   :: [a]
  , warnings :: [String]
  } deriving (Show, Eq)

-- | Split file contents into numbered data lines.
--
--   * 'zip [1 ..]' pairs each line with its line number. [1 ..] is an
--     infinite list; LAZINESS means zip simply stops when the lines run
--     out.
--   * '\r' is removed so files saved on Windows work everywhere.
--   * A byte-order mark (added by Excel) is removed from the start.
--   * Blank lines and the header line are dropped.
dataLines :: String -> String -> [(Int, String)]
dataLines firstColumn contents =
  [ (n, line)
  | (n, raw) <- zip [1 ..] (lines (dropWhile (== '\xFEFF') contents))
  , let line = filter (/= '\r') raw
  , not (all (`elem` " \t") line)
  , not (n == 1 && (firstColumn ++ ",") `isPrefixOf` lowerCase (trim line))
  ]

-- | Apply a row parser to every data line and separate the successes
-- from the failures. HIGHER-ORDER: the row parser is a parameter, so
-- the same function reads both transactions and budgets.
parseRows :: String -> ([String] -> Either String a) -> String -> [(Int, Either String a)]
parseRows firstColumn rowParser contents =
  [ (n, parseCsvLine line >>= rowParser)     -- '>>=' chains two Either steps
  | (n, line) <- dataLines firstColumn contents ]

-- | Turn the per-line results into values and warnings.
-- 'foldr' walks the list once, building both lists at the same time.
collect :: [(Int, Either String a)] -> ([(Int, a)], [String])
collect = foldr step ([], [])
  where
    step (n, Right v)  (vs, ws) = ((n, v) : vs, ws)
    step (n, Left err) (vs, ws) = (vs, ("Line " ++ show n ++ " skipped: " ++ err) : ws)

-- | One transaction row: exactly six columns, validated by the SAME
-- 'buildTransaction' used for keyboard input.
rowToTransaction :: [String] -> Either String Transaction
rowToTransaction [i, d, a, t, c, desc] = do
  tid <- parseInt i
  if tid < 1 then Left "transaction ID must be 1 or more" else Right ()
  buildTransaction tid d a t c desc
rowToTransaction cols =
  Left ("expected 6 columns but found " ++ show (length cols))

-- | Keep the first transaction with each ID and warn about later ones.
--
-- RECURSION with an accumulating 'Set' of IDs already seen.
dropDuplicateIds :: Set.Set Int -> [(Int, Transaction)] -> ([Transaction], [String])
dropDuplicateIds _ [] = ([], [])
dropDuplicateIds seen ((n, tx) : rest)
  | txId tx `Set.member` seen =
      let (kept, ws) = dropDuplicateIds seen rest
      in  (kept, ("Line " ++ show n ++ " skipped: duplicate transaction ID "
                  ++ show (txId tx)) : ws)
  | otherwise =
      let (kept, ws) = dropDuplicateIds (Set.insert (txId tx) seen) rest
      in  (tx : kept, ws)

-- | Parse the whole transactions file (pure).
parseTransactionsCsv :: String -> LoadResult Transaction
parseTransactionsCsv contents = LoadResult (sortByDate unique) (rowWarnings ++ dupWarnings)
  where
    (rows, rowWarnings)   = collect (parseRows "id" rowToTransaction contents)
    (unique, dupWarnings) = dropDuplicateIds Set.empty rows

-- | Render transactions as CSV text, header first.
renderTransactionsCsv :: [Transaction] -> String
renderTransactionsCsv txs =
  unlines (renderCsvRow transactionsHeader : map (renderCsvRow . toFields) (sortByDate txs))
  where
    toFields tx =
      [ show (txId tx)
      , formatDate (txDate tx)
      , showMoneyPlain (txAmount tx)
      , show (txType tx)
      , show (txCategory tx)
      , txDescription tx
      ]

-- | One budget row: month (MM-YYYY), category, limit.
rowToBudget :: [String] -> Either String Budget
rowToBudget [m, c, l] = buildBudget m c l
rowToBudget cols      = Left ("expected 3 columns but found " ++ show (length cols))

-- | Parse the budgets file. If the same month and category appear twice,
-- the later row wins ('setBudget' replaces).
parseBudgetsCsv :: String -> LoadResult Budget
parseBudgetsCsv contents = LoadResult (foldl (flip setBudget) [] (map snd rows)) ws
  where
    (rows, ws) = collect (parseRows "month" rowToBudget contents)

renderBudgetsCsv :: [Budget] -> String
renderBudgetsCsv bs =
  unlines (renderCsvRow budgetsHeader : map (renderCsvRow . toFields) sorted)
  where
    sorted = sortOn (\b -> (budgetMonth b, budgetCategory b)) bs
    toFields b =
      [ formatMonthCode (budgetMonth b)
      , show (budgetCategory b)
      , showMoneyPlain (budgetLimit b)
      ]

------------------------------------------------------------------------
-- IO PART: files
------------------------------------------------------------------------

-- | Read a whole text file STRICTLY.
--
-- WHY STRICT? Haskell's ordinary 'readFile' is LAZY: it returns at once
-- and reads the file only as the characters are used, keeping the file
-- open meanwhile. If we then write to the same file (load, change,
-- save), the file is still open for reading and GHC reports
-- "resource busy (file is locked)".
--
-- Forcing the whole string with 'evaluate (length s)' makes the reading
-- happen NOW, inside 'withFile', which then closes the file. This is
-- the one place where laziness has to be switched off on purpose.
readTextFile :: FilePath -> IO String
readTextFile path = withFile path ReadMode $ \h -> do
  hSetEncoding h utf8
  s <- hGetContents h
  _ <- evaluate (length s)
  pure s

-- | Write a file safely: write to a temporary file first, then rename it
-- over the real one. If the program is interrupted while writing, the
-- original file is left intact.
writeTextFile :: FilePath -> String -> IO ()
writeTextFile path contents = do
  let tmp = path ++ ".tmp"
  withFile tmp WriteMode $ \h -> do
    hSetEncoding h utf8
    hPutStr h contents
  renameFile tmp path

-- | Run an IO action, turning any IO exception into a 'Left' message.
-- 'try' returns Either the exception or the result.
safely :: String -> IO a -> IO (Either String a)
safely what action = do
  result <- try action
  pure $ case result of
    Left err -> Left (what ++ ": " ++ show (err :: IOException))
    Right v  -> Right v

-- | Read a file if it exists. Three outcomes:
--   Right Nothing   – no such file (normal on first run)
--   Right (Just s)  – the contents
--   Left msg        – the file exists but could not be read
readIfExists :: FilePath -> IO (Either String (Maybe String))
readIfExists path = do
  exists <- doesFileExist path
  if exists
    then safely ("Could not read " ++ path) (Just <$> readTextFile path)
    else pure (Right Nothing)

-- | Generic loader: read the file and parse it with a pure parser.
-- HIGHER-ORDER FUNCTION in IO: the parser is passed in.
loadWith :: (String -> LoadResult a) -> String -> FilePath -> IO (LoadResult a)
loadWith parser what path = do
  result <- readIfExists path
  pure $ case result of
    Left err        -> LoadResult [] [err ++ " - starting with no " ++ what ++ "."]
    Right Nothing   -> LoadResult [] ["No " ++ what ++ " file found at " ++ path
                                      ++ " - starting with no " ++ what ++ "."]
    Right (Just s)  -> parser s

loadTransactions :: FilePath -> IO (LoadResult Transaction)
loadTransactions = loadWith parseTransactionsCsv "transactions"

loadBudgets :: FilePath -> IO (LoadResult Budget)
loadBudgets = loadWith parseBudgetsCsv "budgets"

-- | Write text into a file inside a directory, creating the directory
-- if needed. Never throws: failures come back as 'Left'.
saveTextFile :: FilePath -> FilePath -> String -> IO (Either String ())
saveTextFile dir path contents = safely ("Could not save " ++ path) $ do
  createDirectoryIfMissing True dir
  writeTextFile path contents

saveTransactions :: FilePath -> [Transaction] -> IO (Either String ())
saveTransactions path = saveTextFile dataDir path . renderTransactionsCsv

saveBudgets :: FilePath -> [Budget] -> IO (Either String ())
saveBudgets path = saveTextFile dataDir path . renderBudgetsCsv
