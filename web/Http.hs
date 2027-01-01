-- |
-- Module      : Http
-- Description : A tiny, PURE model of HTTP requests and responses.
--
-- The web server receives raw text from the browser. This module turns
-- that text into a 'Request' value and turns a 'Response' value back
-- into text. Nothing here touches the network: it is all pure string
-- processing, so it can be tested like any other function.
--
-- The request text is given to us as BYTES (one Char per byte, values
-- 0-255). Form values are percent-encoded UTF-8, so 'urlDecode' first
-- turns "%E2%82%B9" back into bytes and then 'decodeUtf8' turns those
-- bytes into the character they stand for.
module Http
  ( Method (..)
  , Request (..)
  , Response (..)
  , parseRequest
  , parseParams
  , urlDecode
  , urlEncode
  , decodeUtf8
  , param
  , header
  , htmlResponse
  , textDownload
  , redirect
  , notFound
  , badRequest
  , forbidden
  , responseHead
  ) where

import Data.Bits  ((.&.), (.|.), shiftL, shiftR)
import Data.Char  (chr, ord, toLower, toUpper, isAscii, isAlphaNum, isHexDigit, digitToInt, intToDigit)
import Data.List  (isPrefixOf)
import Data.Maybe (fromMaybe)

import Validation (trim, splitOn)

------------------------------------------------------------------------
-- Types
------------------------------------------------------------------------

-- | The HTTP methods we care about; anything else is kept by name.
data Method = GET | POST | OtherMethod String
  deriving (Show, Eq)

data Request = Request
  { reqMethod  :: Method
  , reqPath    :: String
  , reqQuery   :: [(String, String)]   -- ^ ?a=1&b=2 in the URL
  , reqHeaders :: [(String, String)]   -- ^ names in lower case
  , reqForm    :: [(String, String)]   -- ^ fields of a submitted form
  } deriving (Show, Eq)

data Response = Response
  { resStatus  :: Int
  , resHeaders :: [(String, String)]
  , resBody    :: String
  } deriving (Show, Eq)

------------------------------------------------------------------------
-- Parsing a request
------------------------------------------------------------------------

-- | Parse the raw text of a request.
--
-- PATTERN MATCHING on the request line: exactly three words
-- ("POST /add HTTP/1.1"), anything else is rejected with 'Left'.
parseRequest :: String -> Either String Request
parseRequest raw =
  case map (filter (/= '\r')) (lines headPart) of
    [] -> Left "empty request"
    (requestLine : headerLines) -> case words requestLine of
      [m, target, _version] ->
        let (path, query) = break (== '?') target
            headers       = [ (map toLower (trim k), trim (drop 1 v))
                            | l <- headerLines
                            , let (k, v) = break (== ':') l
                            , not (null v) ]
            isForm        = maybe False ("application/x-www-form-urlencoded" `isPrefixOf`)
                                  (lookup "content-type" headers)
        in  Right Request
              { reqMethod  = toMethod m
              , reqPath    = urlDecode path
              , reqQuery   = parseParams (drop 1 query)
              , reqHeaders = headers
              , reqForm    = if isForm then parseParams body else []
              }
      _ -> Left "malformed request line"
  where
    (headPart, body) = breakOn "\r\n\r\n" raw

toMethod :: String -> Method
toMethod "GET"  = GET
toMethod "POST" = POST
toMethod other  = OtherMethod other

-- | Split a string at the first occurrence of a pattern.
-- RECURSION with an accumulator holding the part already passed.
breakOn :: String -> String -> (String, String)
breakOn pat = go []
  where
    go acc s
      | pat `isPrefixOf` s = (reverse acc, drop (length pat) s)
    go acc (c : cs)        = go (c : acc) cs
    go acc []              = (reverse acc, [])

-- | "a=1&b=hello+world" -> [("a","1"), ("b","hello world")]
-- LIST COMPREHENSION over the '&'-separated pairs.
parseParams :: String -> [(String, String)]
parseParams s =
  [ (urlDecode k, urlDecode (drop 1 v))
  | pair <- splitOn '&' s
  , not (null pair)
  , let (k, v) = break (== '=') pair ]

-- | Look up a parameter; a missing one is the empty string.
param :: String -> [(String, String)] -> String
param name = fromMaybe "" . lookup name

header :: String -> Request -> Maybe String
header name = lookup name . reqHeaders

------------------------------------------------------------------------
-- Percent-encoding and UTF-8
------------------------------------------------------------------------

-- | Undo form encoding: '+' is a space, "%41" is the byte 0x41.
-- Function composition: first recover the bytes, then decode UTF-8.
urlDecode :: String -> String
urlDecode = decodeUtf8 . bytes
  where
    bytes ('+' : rest) = ' ' : bytes rest
    bytes ('%' : a : b : rest)
      | isHexDigit a && isHexDigit b = chr (16 * digitToInt a + digitToInt b) : bytes rest
    bytes (c : rest)   = c : bytes rest
    bytes []           = []

-- | Decode UTF-8 bytes (one Char per byte) into characters.
--
-- RECURSION + GUARDS: the first byte says how many continuation bytes
-- follow (0, 1, 2 or 3). An invalid sequence becomes U+FFFD, the
-- standard replacement character, instead of crashing.
decodeUtf8 :: String -> String
decodeUtf8 [] = []
decodeUtf8 (c : rest)
  | b < 0x80               = c : decodeUtf8 rest
  | b >= 0xC0 && b < 0xE0  = multi 1 (b .&. 0x1F)
  | b >= 0xE0 && b < 0xF0  = multi 2 (b .&. 0x0F)
  | b >= 0xF0 && b < 0xF8  = multi 3 (b .&. 0x07)
  | otherwise              = '\xFFFD' : decodeUtf8 rest
  where
    b = ord c
    isContinuation x = ord x .&. 0xC0 == 0x80
    multi n start =
      let (conts, rest') = splitAt n rest
          value          = foldl (\acc x -> (acc `shiftL` 6) .|. (ord x .&. 0x3F)) start conts
          valid          = length conts == n && all isContinuation conts
                           && value <= 0x10FFFF && not (value >= 0xD800 && value <= 0xDFFF)
      in  if valid then chr value : decodeUtf8 rest' else '\xFFFD' : decodeUtf8 rest

-- | The UTF-8 bytes of one character.
utf8Bytes :: Char -> [Int]
utf8Bytes ch
  | n < 0x80    = [n]
  | n < 0x800   = [0xC0 .|. shiftR n 6, cont n]
  | n < 0x10000 = [0xE0 .|. shiftR n 12, cont (shiftR n 6), cont n]
  | otherwise   = [0xF0 .|. shiftR n 18, cont (shiftR n 12), cont (shiftR n 6), cont n]
  where
    n      = ord ch
    cont x = 0x80 .|. (x .&. 0x3F)

-- | Encode text for use inside a URL (used for redirect messages).
urlEncode :: String -> String
urlEncode = concatMap enc
  where
    enc c
      | isAscii c && isAlphaNum c = [c]
      | c `elem` "-_.~"           = [c]
      | c == ' '                  = "+"
      | otherwise                 = concatMap hex (utf8Bytes c)
    hex byte = ['%', toUpper (intToDigit (byte `div` 16)), toUpper (intToDigit (byte `mod` 16))]

------------------------------------------------------------------------
-- Responses
------------------------------------------------------------------------

htmlResponse :: String -> Response
htmlResponse body = Response 200 [("Content-Type", "text/html; charset=utf-8")] body

-- | A plain-text file the browser downloads instead of showing.
textDownload :: FilePath -> String -> Response
textDownload fileName body = Response 200
  [ ("Content-Type", "text/plain; charset=utf-8")
  , ("Content-Disposition", "attachment; filename=\"" ++ fileName ++ "\"") ]
  body

-- | "See Other": after a form is submitted, send the browser to a page
-- with GET, so refreshing does not submit the form twice.
redirect :: String -> Response
redirect location = Response 303 [("Location", location)] ""

notFound, badRequest, forbidden :: String -> Response
notFound   = Response 404 [("Content-Type", "text/html; charset=utf-8")]
badRequest = Response 400 [("Content-Type", "text/plain; charset=utf-8")]
forbidden  = Response 403 [("Content-Type", "text/plain; charset=utf-8")]

-- | The status line and headers. The body length is given in BYTES,
-- which the server knows only after encoding the body as UTF-8.
responseHead :: Response -> Int -> String
responseHead r byteLength =
  "HTTP/1.1 " ++ show (resStatus r) ++ " " ++ reason (resStatus r) ++ "\r\n"
    ++ concat [ k ++ ": " ++ v ++ "\r\n"
              | (k, v) <- resHeaders r ++ [ ("Content-Length", show byteLength)
                                          , ("Cache-Control", "no-store")
                                          , ("Connection", "close") ] ]
    ++ "\r\n"
  where
    reason :: Int -> String
    reason 200 = "OK"
    reason 303 = "See Other"
    reason 400 = "Bad Request"
    reason 403 = "Forbidden"
    reason 404 = "Not Found"
    reason _   = "Error"
