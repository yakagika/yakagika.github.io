-- | 本文の最初の段落から, meta description に使う短い説明文を取り出す.
-- front matter に description を持たないページ (分野のブロック, 講義の並びの回,
-- 講義資料の章) の検索結果の説明文に使う.
--
-- <article> の中で, ナビゲーション・見出し・囲み・表などの中にない最初の段落のうち,
-- 数式を含まず, 30 字以上のものを選ぶ. 長ければ 120 字以内の文の切れ目で切る.
module LeadParagraph (leadParagraph) where

import           Data.Char (isSpace)
import           Data.List (isInfixOf)
import qualified Text.HTML.TagSoup as HTML

-- | 本文の HTML から説明文を取り出す. 条件に合う段落が無ければ Nothing.
leadParagraph :: String -> Maybe String
leadParagraph html = go (dropWhile (not . HTML.isTagOpenName "article") (HTML.parseTags html))
  where
    go [] = Nothing
    go (HTML.TagOpen name _ : rest)
        | name `elem` skipped = go (skipElement name rest)
        | name == "p" =
            let (inside, after) = break (HTML.isTagCloseName "p") rest
                text = normalize (HTML.innerText inside)
            in if usable inside text then Just (shorten text) else go after
        | otherwise = go rest
    go (_ : rest) = go rest

    usable inside text = length text >= 30 && not (any isMath inside)
    isMath (HTML.TagOpen "span" attrs) = maybe False ("math" `isInfixOf`) (lookup "class" attrs)
    isMath _ = False

-- 中の段落を説明文に使わない要素.
skipped :: [String]
skipped = [ "nav", "header", "aside", "details", "figure", "table", "footer", "blockquote"
          , "h1", "h2", "h3", "h4", "h5", "h6", "pre", "ul", "ol", "script", "style" ]

-- 同じ名前の要素の入れ子を数えて, 閉じタグの後ろまで読み飛ばす.
skipElement :: String -> [HTML.Tag String] -> [HTML.Tag String]
skipElement name = loop (1 :: Int)
  where
    loop _ [] = []
    loop depth (t : ts)
        | HTML.isTagOpenName name t = loop (depth + 1) ts
        | HTML.isTagCloseName name t = if depth == 1 then ts else loop (depth - 1) ts
        | otherwise = loop depth ts

normalize :: String -> String
normalize = unwords . words . map (\c -> if isSpace c then ' ' else c)

-- 120 字を超えるときは, 120 字以内で最後の文の切れ目 (". " か "。") で切る.
-- 切れ目が前半にしか無ければ 120 字で切って "…" を付ける.
shorten :: String -> String
shorten text
    | length text <= limit = text
    | otherwise = case [i | (i, c) <- zip [1 ..] head', c == '。' || (c == '.' && nextIsSpace i)] of
        cuts@(_ : _) | last cuts >= limit `div` 2 -> take (last cuts) text
        _ -> take limit text ++ "…"
  where
    limit = 120
    head' = take limit text
    nextIsSpace i = case drop i text of
        (c : _) -> isSpace c
        [] -> True
