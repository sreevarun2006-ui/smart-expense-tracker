-- |
-- Module      : Main (web version)
-- Description : The web server: the ONLY module of the web app that does IO.
--
-- Run from the project folder:
--     runghc -isrc -iweb web/WebServer.hs            (Linux / macOS)
--     runghc -lws2_32 -isrc -iweb web\WebServer.hs   (Windows)
-- then open  http://127.0.0.1:8080  in a browser.
--
-- The server handles one request at a time in a recursive loop,
-- carrying the 'AppState' as an argument exactly like the CLI's
-- 'mainLoop'. There are no global variables and no mutable state.
module Main (main) where

import Control.Exception (SomeException, evaluate, finally, try)
import Control.Monad     (forM_)
import qualified Data.ByteString       as B
import qualified Data.ByteString.Char8 as B8
import qualified Data.Text             as T
import qualified Data.Text.Encoding    as TE
import Sockets
import System.Environment (getArgs)
import System.IO

import Types
import Storage
import Http
import WebApp

-- | Only this computer can connect: the server listens on 127.0.0.1.
host :: String
host = "127.0.0.1"

main :: IO ()
main = withSockets $ do
  hSetBuffering stdout NoBuffering
  args <- getArgs
  let port = case args of
        (p : _) | not (null p) && all (`elem` "0123456789") p -> p
        _                                                     -> "8080"
  txResult     <- loadTransactions transactionsFile
  budgetResult <- loadBudgets budgetsFile
  forM_ (warnings txResult ++ warnings budgetResult) $ \w -> putStrLn ("  [!] " ++ w)
  let state = AppState (loaded txResult) (loaded budgetResult)
  putStrLn ("  Loaded " ++ show (length (stTransactions state)) ++ " transactions and "
            ++ show (length (stBudgets state)) ++ " budgets.")
  started <- try (listenLocal (read port)) :: IO (Either SomeException Socket)
  case started of
    Left err   -> putStrLn ("\n  [!] " ++ show err)
    Right sock -> do
      putStrLn  "\n  Smart Expense Tracker is running."
      putStrLn ("  Open  http://" ++ host ++ ":" ++ port ++ "  in your browser.")
      putStrLn  "  To stop the server, close this window (or press Ctrl+C).\n"
      serve sock state `finally` closeSocket sock

-- | The server loop: RECURSION carrying the current state.
serve :: Socket -> AppState -> IO ()
serve sock st = do
  conn   <- acceptConn sock
  result <- try (answerOne conn st) :: IO (Either SomeException AppState)
  closeSocket conn
  case result of
    Left err  -> do
      putStrLn ("  [!] A request failed and was skipped: " ++ show err)
      serve sock st
    Right st' -> serve sock st'

-- | Read one request, run the pure 'handle', send the response, then
-- carry out the effects it asked for.
answerOne :: Socket -> AppState -> IO AppState
answerOne conn st = do
  raw <- readRequest conn
  case parseRequest (B8.unpack raw) of
    Left err -> do
      sendResponse conn (badRequest ("Bad request: " ++ err))
      pure st
    Right req
      | reqMethod req == POST && not (sameOrigin req) -> do
          sendResponse conn (forbidden "Forms may only be sent from this app's own pages.")
          pure st
      | otherwise -> do
          let out = handle st req
          _ <- evaluate (length (resBody (outResponse out)))   -- build the page before sending
          -- Save first, then answer: when the browser shows "saved",
          -- the CSV file really has been written.
          mapM_ (runEffect (outState out)) (outEffects out)
          sendResponse conn (outResponse out)
          logRequest req (outResponse out)
          pure (outState out)

-- | A form POST must come from our own pages (protects against other
-- websites submitting forms to this local server).
sameOrigin :: Request -> Bool
sameOrigin req = case header "origin" req of
  Nothing -> True
  Just o  -> o `elem` [ "http://" ++ h ++ ":" ++ p | h <- [host, "localhost"], p <- ports ]
  where
    ports = [ drop 1 (dropWhile (/= ':') hostHeader) | Just hostHeader <- [header "host" req] ]

-- | Read until the end of the headers, then the body (Content-Length).
-- RECURSION accumulating the bytes received so far.
readRequest :: Socket -> IO B.ByteString
readRequest conn = go B.empty
  where
    limit = 1024 * 1024
    go acc = do
      let (headPart, rest) = B.breakSubstring (B8.pack "\r\n\r\n") acc
      if B.null rest
        then more acc
        else do
          let needed = contentLength headPart
          if B.length rest - 4 >= needed || B.length acc > limit
            then pure acc
            else more acc
    more acc = do
      chunk <- recvBytes conn 65536
      if B.null chunk then pure acc else go (acc <> chunk)

-- | The Content-Length header, or 0.
contentLength :: B.ByteString -> Int
contentLength headPart =
  case [ v | l <- B8.lines headPart
           , let (k, v) = B8.break (== ':') l
           , B8.map toLowerAscii (B8.strip k) == B8.pack "content-length" ] of
    (v : _) -> case B8.readInt (B8.strip (B8.drop 1 v)) of
                 Just (n, _) -> n
                 Nothing     -> 0
    []      -> 0
  where
    toLowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

sendResponse :: Socket -> Response -> IO ()
sendResponse conn r = do
  let body = TE.encodeUtf8 (T.pack (resBody r))
  sendAllBytes conn (B8.pack (responseHead r (B.length body)) <> body)

-- | Effects requested by the pure core, performed here.
runEffect :: AppState -> Effect -> IO ()
runEffect st SaveTransactions  = saveTransactions transactionsFile (stTransactions st) >>= report
runEffect st SaveBudgets       = saveBudgets budgetsFile (stBudgets st) >>= report
runEffect _  (WriteReport p s) = saveTextFile reportsDir p s >>= report

report :: Either String () -> IO ()
report = either (\e -> putStrLn ("  [!] " ++ e)) pure

logRequest :: Request -> Response -> IO ()
logRequest req r = putStrLn ("  " ++ showMethod (reqMethod req) ++ " " ++ reqPath req
                             ++ " -> " ++ show (resStatus r))
  where
    showMethod GET             = "GET "
    showMethod POST            = "POST"
    showMethod (OtherMethod m) = m
