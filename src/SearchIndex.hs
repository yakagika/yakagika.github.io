{-# LANGUAGE OverloadedStrings #-}
-- | サイト内検索の索引 (search-index.json). 出来上がったページの HTML の <article> を見出しごとの節に分け,
-- 節の id, 見出し, 本文の文字列を書き出す. 照合は js/search.js がブラウザの中で行う.
--
-- 索引に入れないもの: 合言葉つきの回答例 (details.protected), ナビゲーション, 別行立ての数式,
-- canonical が別のページを指すページ (本文が参考資料と同じ講義のページ).
module SearchIndex (SearchPage, searchPage, encodeSearchIndex) where

import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy.Char8 as LB
import           Data.List (isSuffixOf, stripPrefix)
import           Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Text.HTML.TagSoup as HTML

-- | URL, 題名, 節の並び.
data SearchPage = SearchPage !T.Text !T.Text ![Section]

-- | 節の id (無ければ空), 見出し (最初の見出しより前は空), 本文.
data Section = Section !T.Text !T.Text !T.Text

instance A.ToJSON SearchPage where
    toJSON (SearchPage url title sections) = A.toJSON (url, title, sections)

instance A.ToJSON Section where
    toJSON (Section anchor heading body) = A.toJSON (anchor, heading, body)

-- | 1 ページ 1 行の JSON の配列. 公開のたびの git の差分を, 変えたページの行だけにする.
encodeSearchIndex :: [SearchPage] -> LB.ByteString
encodeSearchIndex pages = LB.concat ["[\n", LB.intercalate ",\n" (map A.encode pages), "\n]\n"]

-- | 引数は サイトの root の URL, サイト内の URL, ページ全体の HTML.
-- <article> の無いページ (一覧など) と, canonical が別のページを指すページは Nothing.
searchPage :: String -> String -> String -> Maybe SearchPage
searchPage root url html
    | null article || maybe False (/= normalizeIndex (root ++ url)) canonical = Nothing
    | otherwise = foldr seq (Just (SearchPage (T.pack url) title sections)) sections
  where
    tags = HTML.parseTags html
    article = takeWhile (not . HTML.isTagCloseName "article")
            $ drop 1 $ dropWhile (not . HTML.isTagOpenName "article") tags
    canonical = case [ normalizeIndex (HTML.fromAttrib "href" t)
                     | t <- tags, HTML.isTagOpenName "link" t, HTML.fromAttrib "rel" t == "canonical" ] of
        (href : _) -> Just href
        []         -> Nothing
    title = clean $ dropSuffix " | yakagika" $ HTML.innerText
          $ takeWhile (not . HTML.isTagCloseName "title") $ dropWhile (not . HTML.isTagOpenName "title") tags
    -- ページの題名と同じ見出しは, 結果に同じ文字列を並べないように空にする.
    sections = [ Section a (if h == title then "" else h) b
               | Section a h b <- splitSections article, not (T.null h && T.null b) ]
    dropSuffix suffix s
        | suffix `isSuffixOf` s = take (length s - length suffix) s
        | otherwise = s

-- | 末尾の index.html の有無をそろえる.
normalizeIndex :: String -> String
normalizeIndex s
    | "/index.html" `isSuffixOf` s = take (length s - length ("index.html" :: String)) s
    | otherwise = s

-- | 見出し (h1〜h6) で本文を分ける. 囲みの中の見出しは id を親の <section> が持つので,
-- 直前に開いた <section> の id を引き継ぐ.
splitSections :: [HTML.Tag String] -> [Section]
splitSections = go "" "" [] ""
  where
    go anchor heading acc _ [] = [close anchor heading acc]
    go anchor heading acc sectionId (t : ts) = case t of
        HTML.TagOpen name attrs
            | isHeading name ->
                let (inside, after) = break (HTML.isTagCloseName name) ts
                    own = fromMaybe "" (lookup "id" attrs)
                    anchor' = if null own then sectionId else own
                in close anchor heading acc
                   : go anchor' (HTML.innerText inside) [] "" (drop 1 after)
            | skipped name attrs -> go anchor heading (" " : acc) sectionId (skipElement name ts)
            | name == "section" -> go anchor heading (" " : acc) (fromMaybe "" (lookup "id" attrs)) ts
            | name `elem` inline -> go anchor heading acc sectionId ts
            | otherwise -> go anchor heading (" " : acc) sectionId ts
        HTML.TagClose name
            | name `elem` inline -> go anchor heading acc sectionId ts
            | otherwise -> go anchor heading (" " : acc) sectionId ts
        HTML.TagText s -> go anchor heading (s : acc) sectionId ts
        _ -> go anchor heading acc sectionId ts

    close anchor heading acc = Section (T.pack anchor) (clean heading) (clean (concat (reverse acc)))

    isHeading ['h', n] = n `elem` ['1' .. '6']
    isHeading _        = False

    -- 前後に空白を入れない要素. 語の途中に空白が入ると照合で見つからなくなる.
    inline = [ "a", "b", "code", "em", "i", "kbd", "mark", "q", "rp", "rt", "ruby", "s", "small", "span"
             , "strong", "sub", "sup", "u", "wbr" ]

skipped :: String -> [HTML.Attribute String] -> Bool
skipped name attrs
    | name `elem` ["nav", "header", "script", "style", "button", "svg"] = True
    | name == "details" = "protected" `elem` classes
    | name == "span" = "math" `elem` classes && "display" `elem` classes
    | otherwise = False
  where
    classes = words (fromMaybe "" (lookup "class" attrs))

-- | 同じ名前の要素の入れ子を数えて, 閉じタグの後ろまで読み飛ばす.
skipElement :: String -> [HTML.Tag String] -> [HTML.Tag String]
skipElement name = loop (1 :: Int)
  where
    loop _ [] = []
    loop depth (t : ts)
        | HTML.isTagOpenName name t = loop (depth + 1) ts
        | HTML.isTagCloseName name t = if depth == 1 then ts else loop (depth - 1) ts
        | otherwise = loop depth ts

-- | 空白の連続を 1 つにし, 行内の数式の区切り \( と \) を外す.
clean :: String -> T.Text
clean = T.unwords . T.words . T.pack . dropDelimiters
  where
    dropDelimiters s
        | Just rest <- stripPrefix "\\(" s = dropDelimiters rest
        | Just rest <- stripPrefix "\\)" s = dropDelimiters rest
    dropDelimiters (c : cs) = c : dropDelimiters cs
    dropDelimiters []       = []
