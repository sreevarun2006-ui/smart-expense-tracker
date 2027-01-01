-- |
-- Module      : Html
-- Description : A minimal, safe HTML builder.
--
-- 'Html' is a NEWTYPE around String, so ordinary text can never be
-- mistaken for markup: the only way to put user data into a page is
-- 'text', which escapes it. A description such as "<script>…" is
-- therefore shown as text, never run by the browser.
--
-- 'Html' is a Monoid, so pieces combine with '<>' and 'mconcat', just
-- as 'Money' does in the core.
module Html
  ( Html
  , renderHtml
  , text
  , raw
  , tag
  , voidTag
  , escapeHtml
  ) where

newtype Html = Html String

instance Semigroup Html where
  Html a <> Html b = Html (a ++ b)

instance Monoid Html where
  mempty = Html ""

renderHtml :: Html -> String
renderHtml (Html s) = s

-- | User or data text: always escaped.
text :: String -> Html
text = Html . escapeHtml

-- | Trusted markup written in this program (CSS, SVG shapes).
raw :: String -> Html
raw = Html

-- | An element with attributes and children.
tag :: String -> [(String, String)] -> [Html] -> Html
tag name attrs children =
  Html ("<" ++ name ++ concatMap attribute attrs ++ ">")
    <> mconcat children
    <> Html ("</" ++ name ++ ">")

-- | An element with no closing tag, such as <input>.
voidTag :: String -> [(String, String)] -> Html
voidTag name attrs = Html ("<" ++ name ++ concatMap attribute attrs ++ ">")

attribute :: (String, String) -> String
attribute (k, v) = " " ++ k ++ "=\"" ++ escapeHtml v ++ "\""

-- | Replace the five characters that have meaning in HTML.
-- PATTERN MATCHING on each character, applied with concatMap.
escapeHtml :: String -> String
escapeHtml = concatMap esc
  where
    esc '&'  = "&amp;"
    esc '<'  = "&lt;"
    esc '>'  = "&gt;"
    esc '"'  = "&quot;"
    esc '\'' = "&#39;"
    esc c    = [c]
