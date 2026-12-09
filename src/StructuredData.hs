{-# LANGUAGE OverloadedStrings #-}
-- | 構造化データ (schema.org の JSON-LD). 検索エンジンと LLM に, ページの種類, 題名,
-- 著者, 公開日を機械が読める形で渡す. トップは WebSite と Person, 記事は BlogPosting,
-- 講義資料・講義の並び・分野は LearningResource にする. 著者はどのページでも
-- トップの Person を @id で指す. JSON は aeson で組み立てる (template で文字列をつながない).
--
-- front matter を持つページは Main の jsonLdField から, 分野と講義の並びのページは
-- BlockViews の titleAndDescription から呼ぶ (後者は題名を front matter に持たないため).
module StructuredData (jsonLdScript, siteRootUrl) where

import qualified Data.Aeson as A
import           Data.Aeson ((.=))
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.Text as AT
import           Data.List (isPrefixOf)
import qualified Data.Text.Lazy as TL
import           Hakyll (toUrl)

siteRootUrl :: String
siteRootUrl = "https://yakagika.github.io"

-- | 出力先の route に応じた <script type="application/ld+json">. 対象外の route は Nothing.
-- 引数は 題名, 説明文, 公開日, 更新日, タグ, 出力先の route.
jsonLdScript :: Maybe String -> Maybe String -> Maybe String -> Maybe String -> [String] -> FilePath
             -> Maybe String
jsonLdScript title description date modified tags route
    | route == "index.html" = Just $ script $ A.object
        [ "@context" .= schema, "@graph" .= [website, person] ]
    | "posts/" `isPrefixOf` route = Just $ script $ page "BlogPosting" "headline"
    | any (`isPrefixOf` route) ["lectures/", "courses/", "fields/"] = Just $ script $ page "LearningResource" "name"
    | otherwise = Nothing
  where
    page :: String -> String -> A.Value
    page kind titleKey = A.object $
        [ "@context" .= schema
        , "@type" .= kind
        , "url" .= (siteRootUrl ++ toUrl route)
        , "inLanguage" .= ("ja" :: String)
        , "author" .= A.object ["@id" .= personId]
        , "image" .= (siteRootUrl ++ "/images/ogp-square.png")
        ]
        ++ optional titleKey title
        ++ optional "description" description
        ++ optional "datePublished" date
        ++ optional "dateModified" modified
        ++ [ "keywords" .= tags | not (null tags) ]
    optional key = maybe [] (\v -> [AK.fromString key .= v]) . nonEmpty
    nonEmpty v = if v == Just "" then Nothing else v

-- aeson は < を escape しないので, 文字列に "</script>" が入ると script がそこで閉じる.
-- JSON で < が現れるのは文字列の中だけなので, \u003c に置き換えても値は変わらない.
script :: A.Value -> String
script v = "<script type=\"application/ld+json\">" ++ concatMap escapeLt (TL.unpack (AT.encodeToLazyText v)) ++ "</script>"
  where
    escapeLt '<' = "\\u003c"
    escapeLt c   = [c]

schema :: String
schema = "https://schema.org"

personId :: String
personId = siteRootUrl ++ "/#person"

person :: A.Value
person = A.object
    [ "@type" .= ("Person" :: String)
    , "@id" .= personId
    , "name" .= ("赤木 茅" :: String)
    , "alternateName" .= ("Kaya Akagi" :: String)
    , "url" .= (siteRootUrl ++ "/")
    , "jobTitle" .= ("准教授" :: String)
    , "affiliation" .= A.object
        [ "@type" .= ("CollegeOrUniversity" :: String)
        , "name" .= ("千葉商科大学" :: String) ]
    , "knowsAbout" .= ([ "経済統計", "リアルタイムエコノミー"
                       , "エージェントベースシミュレーション", "Haskell", "交換代数" ] :: [String])
    , "sameAs" .= ([ "https://researchmap.jp/k-akagi"
                   , "https://github.com/yakagika"
                   , "https://orcid.org/0000-0002-6094-8210"
                   , "https://portal.cuc.ac.jp/kg/japanese/researchersHtml/002004/002004_Researcher.html"
                   , "https://www.esri.cao.go.jp/jp/esri/prj/menu/member.html" ] :: [String])
    ]

website :: A.Value
website = A.object
    [ "@type" .= ("WebSite" :: String)
    , "@id" .= (siteRootUrl ++ "/#website")
    , "name" .= ("yakagika" :: String)
    , "url" .= (siteRootUrl ++ "/")
    , "inLanguage" .= ("ja" :: String)
    , "author" .= A.object ["@id" .= personId]
    ]
