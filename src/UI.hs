-- |
-- Module      : UI
-- Description : Console input helpers (the only interactive IO code).
--
-- These functions show how the IO MONAD sequences actions with
-- do-notation, and how RECURSION replaces loops: an input helper keeps
-- calling itself until the user types something valid.
--
-- Every helper takes a PURE parser of type  String -> Either String a
-- from the Validation module. That is a HIGHER-ORDER FUNCTION in IO:
-- the helper handles the conversation, the parser decides what is valid.
module UI
  ( prompt
  , askValid
  , askWithDefault
  , askOptional
  , askYesNo
  , askCategory
  , askMonth
  , pause
  , say
  , section
  , showError
  , showWarning
  , showSuccess
  ) where

import System.Exit (exitSuccess)
import System.IO

import Types
import Validation (parseCategoryChoice, parseYesNo, parseYearMonth, trim)
import Render     (heading)

-- | Print a label, then read one line (trimmed).
--
-- If input has ended (for example when a demo script is piped into the
-- program), exit politely instead of crashing. All changes are saved
-- the moment they are made, so nothing is lost.
prompt :: String -> IO String
prompt label = do
  putStr label
  hFlush stdout
  eof <- isEOF
  if eof
    then do
      putStrLn "\n\n  (End of input - exiting. All changes were already saved.)"
      exitSuccess
    else trim <$> getLine          -- 'fmap' (<$>) applies trim INSIDE IO

-- | Ask until the parser accepts the answer.
--
-- RECURSION IN IO: on invalid input we print the parser's error message
-- and call 'askValid' again. There is no loop variable and no 'while'.
askValid :: String -> (String -> Either String a) -> IO a
askValid label parser = do
  input <- prompt label
  case parser input of
    Right value -> pure value
    Left err    -> do
      showError err
      askValid label parser

-- | Like 'askValid', but pressing Enter accepts a default value.
askWithDefault :: String -> a -> (String -> Either String a) -> IO a
askWithDefault label def parser = askValid label withDefault
  where
    withDefault ""  = Right def
    withDefault txt = parser txt

-- | Like 'askValid', but pressing Enter returns 'Nothing' (skip/cancel).
-- 'fmap Just . parser' wraps a successful parse in 'Just'.
askOptional :: String -> (String -> Either String a) -> IO (Maybe a)
askOptional label parser = askValid label optional
  where
    optional "" = Right Nothing
    optional s  = fmap Just (parser s)

askYesNo :: String -> IO Bool
askYesNo label = askValid label parseYesNo

-- | Show the allowed categories as a numbered list and ask for one.
-- The numbered list is built with 'zip [1 ..]' (laziness again).
askCategory :: [Category] -> IO Category
askCategory options = do
  putStrLn "  Categories:"
  putStrLn ("    " ++ unwords [ show n ++ "." ++ show c | (n, c) <- zip [1 :: Int ..] options ])
  askValid "  Category (number or name): " (parseCategoryChoice options)

-- | Ask for a month (MM-YYYY), offering a default when one is known.
askMonth :: String -> Maybe YearMonth -> IO YearMonth
askMonth label Nothing   = askValid ("  " ++ label ++ " (MM-YYYY): ") parseYearMonth
askMonth label (Just ym) =
  askWithDefault ("  " ++ label ++ " (MM-YYYY) [Enter = " ++ formatMonthCode ym ++ "]: ")
                 ym parseYearMonth

pause :: IO ()
pause = () <$ prompt "\n  Press Enter to return to the menu..."

say :: String -> IO ()
say = putStr

section :: String -> IO ()
section title = putStr ("\n" ++ heading title)

showError, showWarning, showSuccess :: String -> IO ()
showError   msg = putStrLn ("  [ERROR] " ++ msg)
showWarning msg = putStrLn ("  [!] " ++ msg)
showSuccess msg = putStrLn ("  [OK] " ++ msg)
