-- |
-- Module      : Transactions
-- Description : Pure operations on the list of transactions.
--
-- IMMUTABILITY: no function here changes its input. "Adding" or
-- "deleting" returns a NEW list; the caller decides what to do with it.
-- The old list still exists unchanged, which makes every function easy
-- to test and impossible to break by sharing data.
module Transactions
  ( -- * Creating and removing
    nextId
  , addTransaction
  , deleteTransaction
  , findTransaction
    -- * Filtering and searching
  , matchesFilter
  , applyFilter
  , searchByKeyword
  , onlyType
  , inMonth
    -- * Ordering
  , sortByDate
  , latestFirst
  , topByAmount
    -- * Months present in the data
  , monthsPresent
  , latestMonth
  ) where

import Data.List  (isInfixOf, sortOn, find, partition)
import Data.Ord   (Down (..))
import qualified Data.Set as Set

import Types
import Validation (lowerCase, trim)

------------------------------------------------------------------------
-- Creating and removing
------------------------------------------------------------------------

-- | The smallest positive ID not already in use.
--
-- LAZY EVALUATION: @[1 ..]@ is an INFINITE list. Haskell only computes
-- elements when they are needed, and the 'case' only needs the first
-- element of the comprehension, so evaluation stops as soon as a free
-- ID is found. In a strict language this line would never terminate.
--
-- LIST COMPREHENSION: "all i from 1 upwards such that i is not used".
--
-- Examples:  nextId []               == 1
--            nextId [tx1, tx2, tx4] == 3   (fills the gap left by a deletion)
nextId :: [Transaction] -> Int
nextId txs = case [ i | i <- [1 ..], i `Set.notMember` usedIds ] of
  (i : _) -> i
  []      -> 1          -- cannot happen: [1 ..] never runs out
  where
    usedIds = Set.fromList (map txId txs)

-- | Add a transaction, keeping the list in chronological order.
-- Returns a NEW list; the argument list is untouched.
addTransaction :: Transaction -> [Transaction] -> [Transaction]
addTransaction tx txs = sortByDate (tx : txs)

-- | Delete by ID.
--
-- Returns 'Either' because deleting a non-existent ID is a user error
-- worth reporting, not something to silently ignore.
-- On success we return the deleted transaction (to show the user) and
-- the new list.
--
-- 'partition' is a higher-order function: it splits a list into the
-- elements that satisfy a predicate and those that do not.
deleteTransaction :: Int -> [Transaction] -> Either String (Transaction, [Transaction])
deleteTransaction targetId txs =
  case partition ((== targetId) . txId) txs of
    ([deleted], remaining) -> Right (deleted, remaining)
    ([], _)                -> Left ("No transaction found with ID " ++ show targetId)
    (_, _)                 -> Left ("Data error: several transactions share ID " ++ show targetId)

-- | Look a transaction up by ID.
--
-- FUNCTION COMPOSITION: @(== targetId) . txId@ is a new function that
-- first extracts the ID, then compares it. 'find' returns 'Maybe'.
findTransaction :: Int -> [Transaction] -> Maybe Transaction
findTransaction targetId = find ((== targetId) . txId)

------------------------------------------------------------------------
-- Filtering and searching
------------------------------------------------------------------------

-- | Does a transaction satisfy a filter?
--
-- PATTERN MATCHING: one equation per 'Filter' constructor.
-- RECURSION: 'AllOf' checks each inner filter by calling
-- 'matchesFilter' again. An empty 'AllOf []' matches everything,
-- because 'all' of an empty list is True.
matchesFilter :: Filter -> Transaction -> Bool
matchesFilter (ByCategory c)        tx = txCategory tx == c
matchesFilter (ByType t)            tx = txType tx == t
matchesFilter (ByMonth ym)          tx = toYearMonth (txDate tx) == ym
matchesFilter (ByKeyword kw)        tx = containsKeyword kw tx
matchesFilter (ByAmountRange lo hi) tx = txAmount tx >= lo && txAmount tx <= hi
matchesFilter (AllOf fs)            tx = all (\f -> matchesFilter f tx) fs

-- | Keep only the transactions matching a filter.
--
-- PARTIAL APPLICATION: @matchesFilter f@ is a function
-- @Transaction -> Bool@, exactly what 'filter' expects.
applyFilter :: Filter -> [Transaction] -> [Transaction]
applyFilter f = filter (matchesFilter f)

-- | Case-insensitive search in the description and the category name.
containsKeyword :: String -> Transaction -> Bool
containsKeyword kw tx =
  needle `isInfixOf` lowerCase (txDescription tx)
    || needle `isInfixOf` lowerCase (show (txCategory tx))
  where
    needle = lowerCase (trim kw)

-- | Convenience wrapper used by the "Search" menu option.
searchByKeyword :: String -> [Transaction] -> [Transaction]
searchByKeyword kw = applyFilter (ByKeyword kw)

-- | Only income or only expense transactions.
onlyType :: TxType -> [Transaction] -> [Transaction]
onlyType t = applyFilter (ByType t)

-- | Only transactions from one month.
inMonth :: YearMonth -> [Transaction] -> [Transaction]
inMonth ym = applyFilter (ByMonth ym)

------------------------------------------------------------------------
-- Ordering
------------------------------------------------------------------------

-- | Oldest first; ties broken by ID so the order is always predictable.
-- 'sortOn' takes a function that extracts the sort key (a lambda here).
sortByDate :: [Transaction] -> [Transaction]
sortByDate = sortOn (\tx -> (txDate tx, txId tx))

-- | Newest first. 'Down' reverses the ordering of whatever it wraps.
latestFirst :: [Transaction] -> [Transaction]
latestFirst = sortOn (\tx -> Down (txDate tx, txId tx))

-- | The @n@ largest transactions.
--
-- FUNCTION COMPOSITION + LAZINESS: 'take n' only demands the first n
-- results of the sort, and GHC's lazy merge sort does not fully sort
-- the rest of the list to produce them.
topByAmount :: Int -> [Transaction] -> [Transaction]
topByAmount n = take n . sortOn (Down . txAmount)

------------------------------------------------------------------------
-- Months
------------------------------------------------------------------------

-- | All distinct months that have at least one transaction, oldest first.
-- A 'Set' removes duplicates and keeps elements ordered.
monthsPresent :: [Transaction] -> [YearMonth]
monthsPresent = Set.toAscList . Set.fromList . map (toYearMonth . txDate)

-- | The most recent month in the data, used as "the current month" by
-- the analytics and insights. This keeps the demo output stable no
-- matter what today's date is.
--
-- PATTERN MATCHING protects against the empty list: 'maximum' would
-- crash on [], so that case is handled first and returns 'Nothing'.
latestMonth :: [Transaction] -> Maybe YearMonth
latestMonth [] = Nothing
latestMonth ts = Just (maximum (map (toYearMonth . txDate) ts))
