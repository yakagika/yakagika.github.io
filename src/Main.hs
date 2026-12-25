--------------------------------------------------------------------------------
{-# LANGUAGE Arrows             #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE OverloadedStrings  #-}
module Main (main) where


--------------------------------------------------------------------------------
import           BlockSite (blockRules, checkedRoutes, generatedMtime, sitemapItems)
import           System.Environment (lookupEnv)
import           Control.Monad   ((>=>))
import           Prelude
import           Data.Functor.Identity (runIdentity)
import           GHC.Fingerprint (fingerprintFingerprints, fingerprintString, getFileHash)
import           System.Directory (listDirectory)
import           System.Exit     (ExitCode)
import           System.FilePath (replaceExtension, takeBaseName, takeDirectory, takeExtension,
                                  takeFileName, (</>))
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified System.Process  as Process
import qualified Text.Pandoc     as Pandoc
import           Text.Pandoc.Shared (stringify)
import           Text.Pandoc.Walk (query, walk)
import qualified Data.Set as S
import Control.Monad (foldM, forM, mplus)
import Data.Char (isAsciiUpper, isDigit, toLower)
import Data.List (elemIndex, find, isPrefixOf, sort, sortBy, sortOn)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Ord (Down(..))
import Text.Read (readMaybe)
import           Data.Time.Clock (UTCTime)
import           Hakyll

import qualified Data.Map as M
import           StructuredData (jsonLdScript, siteRootUrl)
import           LeadParagraph (leadParagraph)
import           SearchIndex (encodeSearchIndex, searchPage)
import           CommitDates (CommitDates, readCommitDates, modifiedDate)
import Text.Pandoc.Highlighting
import Skylighting.Types (Style(..), TokenStyle(..), TokenType(..), defStyle, toColor)

--------------------------------------------------------------------------------
-- KaTeX context
mathCtx :: Context a
mathCtx = field "katex" $ \item -> do
  katex <- getMetadataField (itemIdentifier item) "katex"
  return $ case katex of
    Just "false" -> ""
    Just "off"   -> ""
    _ ->
      "<link rel=\"stylesheet\" href=\"https://cdn.jsdelivr.net/npm/katex@0.16.0/dist/katex.min.css\" integrity=\"sha384-Xi8rHCmBmhbuyyhbI88391ZKP2dmfnOl4rT9ZfRI7mLTdk1wblIUnrIq35nqwEvC\" crossorigin=\"anonymous\">\n\
      \<script defer src=\"https://cdn.jsdelivr.net/npm/katex@0.16.0/dist/katex.min.js\" integrity=\"sha384-X/XCfMm41VSsqRNQgDerQczD69XqmjOOOwYQvr/uuC+j4OPoNhVgjdGFwhvN02Ja\" crossorigin=\"anonymous\"></script>\n\
      \<script defer src=\"https://cdn.jsdelivr.net/npm/katex@0.16.0/dist/contrib/auto-render.min.js\" integrity=\"sha384-+XBljXPPiv+OzfbB3cVmLHf4hdUFHlWNZN5spNQ7rmHTXpd7WvJum6fIACpNNfIR\" crossorigin=\"anonymous\" onload=\"renderMathInElement(document.body);\"></script>"
--------------------------------------------------------------------------------
-- Pandoc styling
--
-- サイト全体が白地 + 黒罫のモノクロ設計なので, コードブロックだけが色を持つ.
-- 彩度の高い配色は本文の白黒と喧嘩するため, breezeDark をベースに全トークンを
-- 低彩度へ差し替える. 背景色は css/base.css の --code-bg と同じ値にしておくこと
-- (言語指定の無い pre は syntax.css の対象外で base.css 側が効くため).
pandocCodeStyle :: Style
pandocCodeStyle = breezeDark
    { backgroundColor           = toColor codeBg
    , defaultColor              = toColor codeFg
    , lineNumberColor           = toColor codeDim
    , lineNumberBackgroundColor = toColor codeBg
    , tokenStyles               = M.fromList
        [ (KeywordTok,        bold   "#ffffff")   -- class / data / instance
        , (ControlFlowTok,    bold   "#e6d3a3")   -- do / if / case
        , (DataTypeTok,       plain  "#9fb8cc")   -- 型
        , (BuiltInTok,        plain  "#9fb8cc")
        , (ExtensionTok,      plain  "#9fb8cc")
        , (AttributeTok,      plain  "#9fb8cc")
        , (FunctionTok,       plain  "#c3b0d8")   -- 関数
        , (StringTok,         plain  "#a9bd8c")   -- 文字列
        , (VerbatimStringTok, plain  "#a9bd8c")
        , (SpecialStringTok,  plain  "#a9bd8c")
        , (CharTok,           plain  "#a9bd8c")
        , (SpecialCharTok,    plain  "#a9bd8c")
        , (DecValTok,         plain  "#d0a45c")   -- 数値
        , (BaseNTok,          plain  "#d0a45c")
        , (FloatTok,          plain  "#d0a45c")
        , (ConstantTok,       plain  "#8fc0c0")
        , (VariableTok,       plain  "#8fc0c0")
        , (ImportTok,         plain  "#9ec49e")
        , (PreprocessorTok,   plain  "#9ec49e")
        , (OtherTok,          plain  "#8f9d95")   -- :: -> => は背景へ退かせる
        , (OperatorTok,       plain  "#8f9d95")
        , (RegionMarkerTok,   plain  "#8f9d95")
        , (CommentTok,        italic codeDim)
        , (DocumentationTok,  italic codeDim)
        , (AnnotationTok,     italic codeDim)
        , (CommentVarTok,     italic codeDim)
        , (InformationTok,    italic codeDim)
        , (WarningTok,        bold   "#c4756f")
        , (AlertTok,          bold   "#c4756f")
        , (ErrorTok,          bold   "#c4756f")
        , (NormalTok,         plain  codeFg)
        ]
    }
  where
    codeBg, codeFg, codeDim :: String
    codeBg  = "#1e1e1e"
    codeFg  = "#d6d6d6"
    codeDim = "#767676"

    plain, bold, italic :: String -> TokenStyle
    plain  c = defStyle { tokenColor = toColor c }
    bold   c = defStyle { tokenColor = toColor c, tokenBold   = True }
    italic c = defStyle { tokenColor = toColor c, tokenItalic = True }

--------------------------------------------------------------------------------
-- Custom ReaderOptions: disable `$...$` math, enable fenced_divs, plus TOC etc.

customReaderOptions :: Pandoc.ReaderOptions
customReaderOptions =
  defaultHakyllReaderOptions

--------------------------------------------------------------------------------
-- Custom WriterOptions: disable `$...$` math, enable fenced_divs, plus TOC etc.
customWriterOptions :: Pandoc.WriterOptions
customWriterOptions = defaultHakyllWriterOptions
  { Pandoc.writerNumberSections  = False
  , Pandoc.writerTableOfContents = False
  , Pandoc.writerTOCDepth        = 3
  , Pandoc.writerTemplate        = Nothing
  , Pandoc.writerHTMLMathMethod  = Pandoc.KaTeX ""
  -- writerSectionDivs を OFF にする理由:
  --   この機能が有効だと, `::: note` (fenced div) 内に見出しを入れたとき
  --   pandoc が <div class="note"> ではなく <section class="note"> を生成し,
  --   id を <section> 側に付ける.
  --   結果として
  --     (1) CSS の `div.note { ... }` が当たらず色が付かない
  --     (2) TOC JS が `heading.id` を参照するため id が空になりリンクが #
  --   の 2 重の不具合が発生する. OFF にすると <div class="note"> と
  --   <hN id="..."> が別要素として出力され, 両方解決する.
  , Pandoc.writerSectionDivs     = False
  , Pandoc.writerExtensions      = Pandoc.enableExtension Pandoc.Ext_fenced_divs
                                 $ Pandoc.enableExtension Pandoc.Ext_tex_math_dollars
                                 $ Pandoc.enableExtension Pandoc.Ext_tex_math_double_backslash
                                 $ Pandoc.enableExtension Pandoc.Ext_tex_math_single_backslash
                                 $ Pandoc.pandocExtensions
  }

--------------------------------------------------------------------------------
-- | Citations
--
-- front matter に @bibliography: <name>@ を書いた章だけ, @bib/<name>.bib@ と
-- @bib/apa.csl@ で pandoc の引用 (@[\@key]@) を処理し, 文献表を出す.
-- 文献表は本文の @::: {#refs}@ の位置に入る (無ければ末尾).
-- 指定の無い章は従来どおり (pandoc は @[\@key]@ を Cite として読むが,
-- 処理しないので元の文字列のまま出力される).
lecturePandocCompiler :: Compiler (Item String)
lecturePandocCompiler = do
  underlying <- getUnderlying
  bibName    <- getMetadataField underlying "bibliography"
  case bibName of
    Nothing   -> pandocCompilerWith customReaderOptions customWriterOptions
    Just name -> do
      doc <- getResourceBody >>= readPandocWith customReaderOptions
      writePandocWith customWriterOptions <$> citeDocument name doc

citeDocument :: String -> Item Pandoc.Pandoc -> Compiler (Item Pandoc.Pandoc)
citeDocument name doc = do
  csl <- load (fromFilePath "bib/apa.csl")
  bib <- load (fromFilePath ("bib/" ++ name ++ ".bib"))
  processed <- processPandocBiblio csl bib (fmap addCitationMeta doc)
  let katakana = katakanaNames (unBiblio (itemBody bib))
  pure $ fmap (japaneseTitles . japaneseNames . givenNameFirst katakana) processed
  where
    -- 本文中の引用から文献表の項目へリンクする.
    addCitationMeta (Pandoc.Pandoc (Pandoc.Meta meta) blocks) =
      Pandoc.Pandoc
        (Pandoc.Meta (M.insert "link-citations" (Pandoc.MetaBool True) meta))
        blocks

-- | 文献表 (@#refs@) の中で, 和文を含む斜体 (書名や誌名) を 『』 で囲んだ立体に替える.
-- APA の CSL は書名と誌名を斜体にするが, 和文の斜体は読みにくく, 和文の文献では
-- 『』 で書名を示すのが通例のため.
japaneseTitles :: Pandoc.Pandoc -> Pandoc.Pandoc
japaneseTitles = walk refsBlock
  where
    refsBlock (Pandoc.Div attr@(ident, _, _) blocks)
      | ident == "refs" = Pandoc.Div attr (walk emphInline blocks)
    refsBlock block = block
    emphInline (Pandoc.Emph inlines)
      | T.any isCJK (stringify inlines) =
          Pandoc.Span ("", ["ja-title"], [])
                      ([Pandoc.Str "『"] ++ inlines ++ [Pandoc.Str "』"])
    emphInline inline = inline

-- | 文献表 (@#refs@) の中で, 和文の名の後ろに付いた頭文字の点を外す
-- (「小西貞則., & 北川源四郎.」を「小西貞則, & 北川源四郎.」にする).
-- 暫定の対処. citeproc 0.8.1.1 は CSL の @initialize-with@ の点を和文の名にも付ける.
-- citeproc 0.14.1.1 で直った (非ラテン文字の名を頭文字にしない, citeproc #189) が,
-- その版は stackage の LTS にまだ無い. resolver をその版を含む snapshot へ上げたら外す.
-- 名が最後の著者のときの点 (「北川源四郎. (2004)」) は APA の区切りなので残す.
japaneseNames :: Pandoc.Pandoc -> Pandoc.Pandoc
japaneseNames = walk refsBlock
  where
    refsBlock (Pandoc.Div attr@(ident, _, _) blocks)
      | ident == "refs" = Pandoc.Div attr (walk strInline blocks)
    refsBlock block = block
    strInline (Pandoc.Str s)
      | Just name <- T.stripSuffix ".," s
      , Just (_, c) <- T.unsnoc name
      , isCJK c = Pandoc.Str (name <> ",")
    strInline inline = inline

-- | 書誌の片仮名の人名について, citeproc の出力 (姓名を区切りなしで連結した文字列) と,
-- 表示する形 (「名・姓」) の対を返す. citeproc は非ラテン文字の名を「姓名」の順に
-- 区切りなしで出すので, 「サルツブルグ, デイヴィッド」が「サルツブルグデイヴィッド」になる.
-- 出力だけからは姓と名の境目が分からないため, 書誌から求める.
katakanaNames :: B.ByteString -> [(T.Text, T.Text)]
katakanaNames bytes =
  case Pandoc.runPure (Pandoc.readBibLaTeX Pandoc.def source) of
    Left err                       -> error ("katakanaNames: " ++ show err)
    Right (Pandoc.Pandoc meta _)   ->
      S.toList . S.fromList $ query names (Pandoc.unMeta meta)
  where
    source = TE.decodeUtf8 bytes
    names (Pandoc.MetaMap fields)
      | Just family <- plain <$> M.lookup "family" fields
      , Just given  <- plain <$> M.lookup "given" fields
      , all isKatakanaName [family, given] = [(family <> given, given <> "・" <> family)]
    names _ = []
    plain (Pandoc.MetaString s) = s
    plain value                 = stringify value
    isKatakanaName name = not (T.null name) && T.any isKatakana name && T.all allowed name
    -- 「トーマス・S」のように, 頭文字のラテン文字が混じる名も片仮名の名として扱う.
    allowed c  = isKatakana c || isAsciiUpper c || c `elem` (". " :: String)
    isKatakana c = c >= '\x30A0' && c <= '\x30FF'

-- | 文献表 (@#refs@) の片仮名の人名を「名・姓」に並べ直す. 本文中の引用は姓だけなので変えない.
givenNameFirst :: [(T.Text, T.Text)] -> Pandoc.Pandoc -> Pandoc.Pandoc
givenNameFirst names = walk refsBlock
  where
    refsBlock (Pandoc.Div attr@(ident, _, _) blocks)
      | ident == "refs" = Pandoc.Div attr (walk strInline blocks)
    refsBlock block = block
    strInline (Pandoc.Str s) = Pandoc.Str (foldr (uncurry T.replace) s names)
    strInline inline         = inline

isCJK :: Char -> Bool
isCJK c = let n = fromEnum c
          in (n >= 0x3040 && n <= 0x30FF)   -- ひらがな, カタカナ
             || (n >= 0x3400 && n <= 0x9FFF) -- 漢字
             || (n >= 0xFF00 && n <= 0xFFEF) -- 全角英数と記号

--------------------------------------------------------------------------------
-- | @style.css@ の版番号. 結合する CSS (@css/*.css@ とコードの配色) の内容の hash の
-- 先頭 10 桁なので, CSS を変えたときだけ変わる.
readCssVersion :: IO String
readCssVersion = do
  files  <- sort . filter ((== ".css") . takeExtension) <$> listDirectory "css"
  hashes <- traverse (getFileHash . ("css" </>)) files
  let codeStyleHash = fingerprintString (styleToCss pandocCodeStyle)
  pure . take 10 . show $ fingerprintFingerprints (codeStyleHash : hashes)

--------------------------------------------------------------------------------
-- | Entry point
main :: IO ()
main = do
  cssVersion <- readCssVersion
  -- css と同じく, 内容を変えたときだけ URL が変わるようにする.
  searchVersion <- take 10 . show <$> getFileHash "js/search.js"
  dates <- readCommitDates
  let siteRoot = siteRootUrl
      versionCtx = constField "cssVersion" cssVersion <> constField "searchVersion" searchVersion <> metaDescriptionField <> autoDescriptionField <> metaTitleField <> pageUrlField siteRoot <> jsonLdField dates
  fixtures <- (== Just "1") <$> lookupEnv "BLOG_FIXTURES"
  let siteConfig = config fixtures
  hakyllWith siteConfig $ checkedRoutes siteConfig $ \pathKey -> do
    outputs <- blockRules fixtures siteRoot customReaderOptions customWriterOptions (versionCtx <> mathCtx) citeDocument
    create ["css/syntax.css"] $ do
      route idRoute
      compile $ do
        makeItem $ styleToCss pandocCodeStyle

    -- Static files
    match ("images/**.jpg" .||. "images/**.png" .||. "images/**.gif" .||.
            "images/**.mp4" .||.
            "favicon.ico" .||. "files/**" .||. "slds_papers/**.pdf" .||.
            "slds_data/**" .||. "slds_code/**") $ do
        route   idRoute
        compile copyFileCompiler

    match "js/*.js" $ do
        route   idRoute
        compile copyFileCompiler

    -- Formula images
    match "images/*.tex" $ do
        route   $ setExtension "png"
        compile $ getResourceBody
            >>= loadAndApplyTemplate "templates/formula.tex" defaultContext
            >>= xelatex >>= pdfToPng

    -- Dot images
    match "images/*.dot" $ do
        route   $ setExtension "png"
        compile $ getResourceLBS >>= traverse (unixFilterLBS "dot" ["-Tpng"])

    -- Bibliographies and citation styles (lecturePandocCompiler が読む)
    match "bib/*.bib" $ compile biblioCompiler
    match "bib/*.csl" $ compile cslCompiler

    -- Compress CSS into one file.
    match "css/*" $ compile compressCssCompiler
    create ["style.css"] $ do
        route idRoute
        compile $ do
            csses <- loadAll "css/*.css"
            makeItem $ unlines $ map itemBody csses

    -- Build tags
    tags <- buildTagsWithList ["posts/*","lectures/**"] (fromCapture "tags/*.html")


    -- Render each and every post
    ------------------------------------------------------------------
    match ("posts/*.md" .||. "posts/*.html" .||. "posts/*.lhs") $ do
        route   $ setExtension ".html"
        compile $ do
                underlying <- getUnderlying
                prev       <- getMetadataField underlying "previousChapter"
                next       <- getMetadataField underlying "nextChapter"
                date       <- getMetadataField underlying "date"
                open       <- isOpen underlying

                let postCtxWithChapters = postCtx dates tags <>
                        chapterNavigationContext prev next <>
                        field "previousChapter" (\_ -> maybe (noResult "no prev") (return . toUrl) prev) <>
                        field "nextChapter" (\_ -> maybe (noResult "no next") (return . toUrl) next) <>
                        field "previousChapterTitle" (\_ -> return "") <>
                        field "nextChapterTitle" (\_ -> return "") <>
                        field "date" (\_ -> return $ fromMaybe "No Date" date) <>
                        constField "category" "Blog"

                if open
                  then pandocCompilerWith customReaderOptions customWriterOptions
                        >>= saveSnapshot "content"
                        >>= return . fmap demoteHeaders
                        >>= loadAndApplyTemplate "templates/post.html" postCtxWithChapters
                        >>= loadAndApplyTemplate "templates/content.html" (defaultContext)
                        >>= loadAndApplyTemplate "templates/default.html" (versionCtx <> mathCtx <> defaultContext <> constField "post" "true")
                        >>= relativizeUrls
                  else makeItem ""
                        >>= saveSnapshot "content"
                        >>= loadAndApplyTemplate "templates/placeholder.html" postCtxWithChapters
                        >>= loadAndApplyTemplate "templates/content.html" defaultContext
                        >>= loadAndApplyTemplate "templates/default.html"
                                (versionCtx <> defaultContext
                                 <> constField "post" "true"
                                 <> constField "noindex" "true")
                        >>= relativizeUrls

    -- Post list (Blog = posts that are NOT categorised as research)
    create ["posts.html"] $ do
        route idRoute
        compile $ do
            posts <- recentFirst =<< loadAll "posts/*"
            -- keep closed items visible but marked "準備中"; drop research posts
            blog <- filterM (fmap not . isResearch) posts
            let ctx = versionCtx <>
                        constField "title" "Posts" <>
                        constField "description" "yakagika のブログ記事の一覧です. Haskell, 交換代数, AI エージェントを使った研究と教育の運用などを扱います." <>
                        listField "posts" (postCtx dates tags) (return blog) <>
                        defaultContext
            makeItem ""
                >>= loadAndApplyTemplate "templates/posts.html" ctx
                >>= loadAndApplyTemplate "templates/content.html" ctx
                >>= loadAndApplyTemplate "templates/default.html" ctx
                >>= relativizeUrls

    -- Research list (posts categorised as research: paper intros, research software, ...)
    create ["research.html"] $ do
        route idRoute
        compile $ do
            posts <- recentFirst =<< loadAll "posts/*"
            research <- filterM isResearch posts
            let ctx = versionCtx <>
                        constField "title" "Research" <>
                        constField "description" "研究に関する記事の一覧です. 交換代数の Haskell ライブラリ exchangealgebra などを扱います." <>
                        listField "posts" (postCtx dates tags) (return research) <>
                        defaultContext
            makeItem ""
                >>= loadAndApplyTemplate "templates/research.html" ctx
                >>= loadAndApplyTemplate "templates/content.html" ctx
                >>= loadAndApplyTemplate "templates/default.html" ctx
                >>= relativizeUrls

    -- Post tags
    tagsRules tags $ \tag pattern -> do
        let title = "Posts tagged " ++ tag

        -- Copied from posts, need to refactor
        route idRoute
        compile $ do
            posts <- recentFirst =<< loadAll pattern
            let ctx = versionCtx <>
                        constField "title" title <>
                        constField "description" ("タグ「" ++ tag ++ "」が付いた記事の一覧です.") <>
                        listField "posts" (postCtx dates tags) (return posts) <>
                        defaultContext
            makeItem ""
                >>= loadAndApplyTemplate "templates/posts.html" ctx
                >>= loadAndApplyTemplate "templates/content.html" ctx
                >>= loadAndApplyTemplate "templates/default.html" ctx
                >>= relativizeUrls

        -- Create RSS feed as well
        version "rss" $ do
            route   $ setExtension "xml"
            compile $ loadAllSnapshots pattern "content"
                >>= filterOpen
                >>= fmap (take 10) . recentFirst
                >>= renderCustomRss (feedConfiguration title) feedCtx


    -- Render each and every lecture
    ------------------------------------------------------------------
    match ("lectures/**.md" .||. "lectures/**.html" .||. "lectures/**.lhs") $ do
        route   $ customRoute $ \ident ->
            "lectures/" ++ replaceExtension (takeFileName (toFilePath ident)) "html"
        compile $ do
            underlying <- getUnderlying
            prev       <- getMetadataField underlying "previousChapter"
            next       <- getMetadataField underlying "nextChapter"
            date       <- getMetadataField underlying "date"
            prevTitle  <- getChapterTitle prev
            nextTitle  <- getChapterTitle next
            series     <- buildSeries underlying
            open       <- isOpen underlying
            let seriesHtml = renderSeriesHtml underlying series

            let postCtxWithChapters = postCtx dates tags <>
                  chapterNavigationContext prev next <>
                  field "previousChapter" (\_ -> maybe (noResult "no prev") (return . toUrl) prev) <>
                  field "nextChapter" (\_ -> maybe (noResult "no next") (return . toUrl) next) <>
                  field "previousChapterTitle" (\_ -> return prevTitle) <>
                  field "nextChapterTitle" (\_ -> return nextTitle) <>
                  field "date" (\_ -> return $ fromMaybe "No Date" date) <>
                  constField "category" "Lecture"
            if open
              then lecturePandocCompiler
                    >>= saveSnapshot "content"
                    >>= return . fmap demoteHeaders
                    >>= loadAndApplyTemplate "templates/lecture.html" postCtxWithChapters
                    >>= loadAndApplyTemplate "templates/content.html" (defaultContext )
                    >>= loadAndApplyTemplate "templates/default.html"
                            (versionCtx <> mathCtx <> defaultContext
                             <> constField "lecture" "true"
                             <> constField "seriesChapters" seriesHtml)
                    >>= relativizeUrls
              else makeItem ""
                    >>= saveSnapshot "content"
                    >>= loadAndApplyTemplate "templates/placeholder.html" postCtxWithChapters
                    >>= loadAndApplyTemplate "templates/content.html" defaultContext
                    >>= loadAndApplyTemplate "templates/default.html"
                            (versionCtx <> defaultContext
                             <> constField "lecture" "true"
                             <> constField "seriesChapters" seriesHtml
                             <> constField "noindex" "true")
                    >>= relativizeUrls


    -- Post tags
    tagsRules tags $ \tag pattern -> do
        let title = "Lectures tagged " ++ tag

        -- Copied from posts, need to refactor
        route idRoute
        compile $ do
            lectures <- recentFirst =<< loadAll pattern
            let ctx = versionCtx <>
                        constField "title" title <>
                        constField "description" ("タグ「" ++ tag ++ "」が付いた講義資料の一覧です.") <>
                        listField "lectures" (postCtx dates tags) (return lectures) <>
                        defaultContext
            makeItem ""
                >>= loadAndApplyTemplate "templates/lectures.html" ctx
                >>= loadAndApplyTemplate "templates/content.html" ctx
                >>= loadAndApplyTemplate "templates/default.html" ctx
                >>= relativizeUrls

        -- Create RSS feed as well
        version "rss" $ do
            route   $ setExtension "xml"
            compile $ loadAllSnapshots pattern "content"
                >>= filterOpen
                >>= fmap (take 10) . recentFirst
                >>= renderCustomRss (feedConfiguration title) feedCtx


    -- Index
    match "pages/index.html" $ do
        route $ customRoute (const "index.html")
        compile $ do
            -- 公開日 (date) の新しい順. ファイルの更新時刻では並べない
            -- (移転先の案内やリンクの追加だけで順序が変わるため. 2026-12-02 本人裁定).
            allPosts <- recentFirst =<< filterOpen =<< loadAll "posts/*"
            -- Research: category が research の記事を featured に関係なく新しい順に 6 件.
            researchPosts <- fmap (take 6) (filterM isResearch allPosts)
            -- Blog: research 以外で featured: false でない記事を新しい順に. 先頭を Featured の枠に,
            -- 残りの 6 件を一覧にする.
            blogPosts <- fmap (take 7) (filterM (fmap not . isResearch) =<< notHidden allPosts)
            let (leadPosts, restPosts) = splitAt 1 blogPosts
            -- Lectures は講義の並びと分野へのカードを pages/index.html に直接書く
            -- (講義一覧のページ pages/lectures.markdown のカードと揃える).
            let indexContext =
                    versionCtx <>
                    constField "isHome" "yes" <>
                    listField "featuredLead" (postCtx dates tags) (return leadPosts) <>
                    listField "posts" (postCtx dates tags) (return restPosts) <>
                    listField "research" (postCtx dates tags) (return researchPosts) <>
                    (if null researchPosts then mempty else constField "hasResearch" "yes") <>
                    field "tags" (\_ -> renderTagCloudChips tags) <>
                    defaultContext



            getResourceBody
                >>= applyAsTemplate indexContext
                >>= loadAndApplyTemplate "templates/content.html" indexContext
                >>= loadAndApplyTemplate "templates/default.html" indexContext
                >>= relativizeUrls

    -- Read templates
    match "templates/*" $ compile $ templateCompiler

    -- Render some static pages
    match (fromList pages) $ do
        route   $ customRoute $ \ident -> replaceExtension (takeFileName (toFilePath ident)) "html"
        compile $ pandocCompilerWith customReaderOptions customWriterOptions
            >>= loadAndApplyTemplate "templates/content.html" defaultContext
            >>= loadAndApplyTemplate "templates/default.html" (versionCtx <> defaultContext)
            >>= relativizeUrls

    -- Render the 404 page, we don't relativize URL's here.
    match "pages/404.html" $ do
        route $ customRoute (const "404.html")
        compile $ pandocCompilerWith customReaderOptions customWriterOptions
            >>= loadAndApplyTemplate "templates/content.html" defaultContext
            >>= loadAndApplyTemplate "templates/default.html" (versionCtx <> defaultContext)

    -- Render RSS feed
    create ["rss.xml"] $ do
        route idRoute
        compile $ do
            loadAllSnapshots "posts/*" "content"
                >>= filterOpen
                >>= fmap (take 10) . recentFirst
                >>= renderCustomRss (feedConfiguration "All posts") feedCtx

    create ["sitemap.xml"] $ do
        route idRoute
        compile $ do
            posts <- filterOpen =<< loadAllSnapshots "posts/*" "content"
            lectures <- filterOpen =<< loadAllSnapshots "lectures/**" "content"
            newPages <- sitemapItems siteConfig pathKey outputs
            let allPosts = posts ++ lectures ++ newPages
            let sitemapCtx = constField "root" siteRoot <>
                             listField "entries" (generatedMtime dates outputs <> postCtx dates tags) (return allPosts)

            makeItem ""
                >>= loadAndApplyTemplate "templates/sitemap.xml" sitemapCtx
                >>= relativizeUrls


    -- サイト内検索の索引. sitemap に載せるページのうち本文を持つものを, 出来上がった HTML から作る.
    create ["search-index.json"] $ do
        route idRoute
        compile $ do
            posts <- filterOpen =<< recentFirst =<< (loadAll "posts/*" :: Compiler [Item String])
            lectures <- filterOpen =<< (loadAll "lectures/**" :: Compiler [Item String])
            newPages <- sitemapItems siteConfig pathKey outputs
            pages <- forM (posts ++ newPages ++ sortOn (chapterOrder . itemIdentifier) lectures) $ \page -> do
                url <- maybe "" toUrl <$> getRoute (itemIdentifier page)
                pure $! searchPage siteRoot url (itemBody page)
            makeItem (encodeSearchIndex (catMaybes pages))

    -- llms.txt: LLM に向けたサイトの案内 (https://llmstxt.org の形式).
    -- 記事は posts から, 講義の並びと分野は BlockSite の llms-blocks から, 講義資料の章は
    -- lectures から作る. 旧 dsp のページ (lectures/dsp) は講義の並びへ移ったので入れない.
    create ["llms.txt"] $ do
        route idRoute
        compile $ do
            posts <- recentFirst =<< filterOpen
                =<< (loadAllSnapshots "posts/*" "content" :: Compiler [Item String])
            lectures <- filterOpen =<< (loadAllSnapshots
                ("lectures/**" .&&. complement "lectures/dsp/**") "content" :: Compiler [Item String])
            blockSections <- loadBody "llms-blocks"
            postLines <- mapM (llmsEntry siteRoot) posts
            lectureLines <- mapM (llmsEntry siteRoot) (sortOn (chapterOrder . itemIdentifier) lectures)
            makeItem $ unlines $
                [ "# yakagika"
                , ""
                , "> 赤木 茅 (Kaya Akagi, 千葉商科大学 基盤教育機構 准教授) の個人サイト. "
                  ++ "経済統計, リアルタイムエコノミー, エージェントベースシミュレーション, "
                  ++ "Haskell (交換代数のライブラリ ExchangeAlgebra) についての記事と, "
                  ++ "データサイエンスと関数型プログラミングの講義資料を日本語で公開している."
                , ""
                , "講義資料は, 講義ごとの並び (courses) と, 複数の講義で共有する分野別の参考資料 (fields) に分かれる. "
                  ++ "講義の並びの各回は, 参考資料のブロックを組み合わせて作る."
                , ""
                , "## 記事"
                , ""
                ] ++ postLines ++ [""] ++ lines blockSections ++
                [ ""
                , "## Optional"
                , ""
                , "- [研究](" ++ siteRoot ++ "/research.html): 研究に関する記事の一覧"
                , "- [講義資料の一覧](" ++ siteRoot ++ "/lectures.html): 講義の並び, 章ごとの講義資料, 参考資料の分野"
                , "- [記事の一覧](" ++ siteRoot ++ "/posts.html)"
                , "- [RSS](" ++ siteRoot ++ "/rss.xml)"
                ] ++ lectureLines

    -- robots.txt: crawler への許可と sitemap の所在.
    match "robots.txt" $ do
        route idRoute
        compile copyFileCompiler

    -- google
    match "google444b04943c3fafb4.html" $ do
        route idRoute
        compile copyFileCompiler

  where
    pages =
        [ "pages/contact.markdown"
        , "pages/lectures.markdown"
        , "pages/slds_papers.markdown"
        ]

    writeXeTex :: Item Pandoc.Pandoc -> Compiler (Item String)
    writeXeTex = traverse $ \pandoc ->
        case Pandoc.runPure (Pandoc.writeLaTeX Pandoc.def pandoc) of
            Left err -> fail $ show err
            Right x  -> return (T.unpack x)

------------------------------------------------------------------
buildTagsWithList :: MonadMetadata m => [Pattern] -> (String -> Identifier) -> m Tags
buildTagsWithList patterns makeId = do
    ids <- concat <$> mapM getMatches patterns
    tagMap <- foldM addTags M.empty ids
    let set' = S.fromList ids
    return $ Tags (M.toList tagMap) makeId (PatternDependency (mconcat patterns) set')
  where
    -- Create a tag map for one page
    addTags tagMap id' = do
        tags <- getTags id'
        let tagMap' = M.fromList $ zip tags $ repeat [id']
        return $ M.unionWith (++) tagMap tagMap'

--------------------------------------------------------------------------------
-- | An entry is open (published) unless its metadata says `open: false`.
-- Missing `open` key defaults to true (backwards compatible).
isOpen :: MonadMetadata m => Identifier -> m Bool
isOpen ident = do
    v <- getMetadataField ident "open"
    return $ case v of
        Just "false" -> False
        Just "False" -> False
        Just "no"    -> False
        _            -> True

--------------------------------------------------------------------------------
filterOpen :: MonadMetadata m => [Item a] -> m [Item a]
filterOpen = filterM (isOpen . itemIdentifier)

--------------------------------------------------------------------------------
-- | boolField wrapper: shows contents when predicate is true, else empty.
openField :: String -> Context a
openField name = field name $ \item -> do
    o <- isOpen (itemIdentifier item)
    if o then return "" else noResult "closed"

--------------------------------------------------------------------------------
postCtx :: CommitDates -> Tags -> Context String
postCtx dates tags = mconcat
    [ field "mtime" (modifiedDate dates . toFilePath . itemIdentifier)
    , dateField "date" "%Y-%m-%d"
    , tagChipsField "tags" tags
    , postCategoryField "category"
    , urlField "url"
    , openField "isOpen"
    , Context $ \key -> case key of
        "title" -> unContext (mapContext escapeHtml defaultContext) key
        _       -> unContext mempty key
    , defaultContext
    ]

--------------------------------------------------------------------------------
-- | Display category for a list card / article header.
--   Anything under lectures/ is a "Lecture"; a post whose frontmatter carries
--   `category: research` is "Research"; everything else is "Blog".
--   Works on mixed tag pages (derived per item, not per route).
postCategoryField :: String -> Context a
postCategoryField key = field key $ \item -> do
    let path = toFilePath (itemIdentifier item)
    if "lectures/" `isPrefixOf` path
        then return "Lecture"
        else do
            research <- isResearch item
            return $ if research then "Research" else "Blog"

--------------------------------------------------------------------------------
-- | A post is "research" when its frontmatter sets `category: research`.
--   Lets Blog / Research be two views over the single posts/ collection
--   (stable URLs, hybrids cross-listed via tags) instead of separate folders.
isResearch :: MonadMetadata m => Item a -> m Bool
isResearch item = do
    mcat <- getMetadataField (itemIdentifier item) "category"
    pure $ fmap (map toLower) mcat == Just "research"

--------------------------------------------------------------------------------
-- | Per-item tag chips without the default ", " separator, so a flex/pill
--   layout renders cleanly. Yields noResult when the item has no tags,
--   so `$if(tags)$` guards against an empty container.
tagChipsField :: String -> Tags -> Context a
tagChipsField key _tags = field key $ \item -> do
    ts <- getTags (itemIdentifier item)
    if null ts
        then noResult "no tags"
        else return $ concatMap chip ts
  where
    chip t = "<a href=\"" ++ toUrl ("tags/" ++ t ++ ".html") ++ "\">" ++ t ++ "</a>"

--------------------------------------------------------------------------------
-- | Site-wide tag cloud rendered as weighted chips. Font/weight emphasis is
--   tiered (1..5) by each tag's frequency relative to the min/max counts.
renderTagCloudChips :: Tags -> Compiler String
renderTagCloudChips = renderTags makeChip concat
  where
    makeChip tag url count minC maxC =
        let tier :: Int
            tier | maxC <= minC = 3
                 | otherwise    = 1 + round (4 * fromIntegral (count - minC)
                                               / fromIntegral (maxC - minC) :: Double)
        in "<a class=\"tag-cloud-chip tier-" ++ show tier ++ "\" href=\"" ++ url
           ++ "\">" ++ tag ++ "<span class=\"tc-count\">" ++ show count
           ++ "</span></a>"


--------------------------------------------------------------------------------
-- | <meta name="description"> と og:description に入れる説明文.
-- front matter の description は escape されずに context に入るので, `"` を含むと
-- 属性値が途中で切れる. ここで escape した値を別の key で渡す.
-- front matter を持たない生成ページでは値を返さず, template 側の既定に落ちる.
metaDescriptionField :: Context a
metaDescriptionField = field "metaDescription" $ \item -> do
    description <- realDescription <$> getMetadataField (itemIdentifier item) "description"
    maybe (noResult "metaDescription") (pure . escapeHtml) description

-- | front matter の description のうち, 説明文として使えるもの (空を除く).
realDescription :: Maybe String -> Maybe String
realDescription (Just d) | not (null d) = Just d
realDescription _ = Nothing

-- | description を持たないページの説明文. default.html を適用する時点の本文
-- (itemBody) の最初の段落から取る. 抽出の条件は LeadParagraph にある.
autoDescriptionField :: Context String
autoDescriptionField = field "autoDescription" $ \item ->
    maybe (noResult "autoDescription") (pure . escapeHtml) (leadParagraph (itemBody item))


-- | og:title に入れる題名. description と同じ理由で escape した値を別の key で渡す.
metaTitleField :: Context a
metaTitleField = field "metaTitle" $ \item -> do
    title <- getMetadataField (itemIdentifier item) "title"
    maybe (noResult "metaTitle") (pure . escapeHtml) title


-- | og:url に入れる絶対 URL. 出力先の route から作るので, `url` を持たない生成ページにも出る.
-- トップは index.html を付けずに / で表す (sitemap と揃える).
pageUrlField :: String -> Context a
pageUrlField root = field "pageUrl" $ \item -> do
    route <- getRoute (itemIdentifier item)
    case route of
        Just "index.html" -> pure (root ++ "/")
        Just path         -> pure (root ++ toUrl path)
        Nothing           -> noResult "pageUrl"


--------------------------------------------------------------------------------
-- | front matter を持つページの構造化データ. 組み立ては StructuredData にある.
jsonLdField :: CommitDates -> Context a
jsonLdField dates = field "jsonLd" $ \item -> do
    let ident = itemIdentifier item
    title <- getMetadataField ident "title"
    description <- realDescription <$> getMetadataField ident "description"
    date <- getMetadataField ident "date"
    modified <- modifiedDate dates (toFilePath ident)
    tags <- getTags ident
    route <- getRoute ident
    maybe (noResult "jsonLd") pure (route >>= jsonLdScript title description date (Just modified) tags)


--------------------------------------------------------------------------------
-- | llms.txt の 1 行: "- [題名](URL): 説明". 説明が無ければ省く.
llmsEntry :: String -> Item a -> Compiler String
llmsEntry root item = do
    let ident = itemIdentifier item
    title <- fromMaybe (toFilePath ident) <$> getMetadataField ident "title"
    description <- realDescription <$> getMetadataField ident "description"
    route <- getRoute ident
    let url = maybe "" ((root ++) . toUrl) route
        note = maybe "" ((": " ++) . unwords . lines) description
    pure ("- [" ++ title ++ "](" ++ url ++ ")" ++ note)

-- | 章の並び順: ディレクトリ, 名前の文字の部分, 名前の番号の順 (fp2 を fp10 より前に置く).
chapterOrder :: Identifier -> (FilePath, String, Int)
chapterOrder ident =
    let path = toFilePath ident
        name = takeBaseName path
        (digitsRev, restRev) = span isDigit (reverse name)
    in (takeDirectory path, reverse restRev, fromMaybe 0 (readMaybe (reverse digitsRev)))


--------------------------------------------------------------------------------
feedCtx :: Context String
feedCtx = mconcat
    [ bodyField "description"
    , Context $ \key -> case key of
        "title" -> unContext (mapContext escapeHtml defaultContext) key
        _       -> unContext mempty key
    , defaultContext
    ]


--------------------------------------------------------------------------------
config :: Bool -> Configuration
config fixtures = defaultConfiguration
  { destinationDirectory = if fixtures then "_fixture_site" else "docs"
  , storeDirectory = if fixtures then "_fixture_cache" else storeDirectory defaultConfiguration
  , tmpDirectory = if fixtures then "_fixture_cache/tmp" else tmpDirectory defaultConfiguration
  , previewHost = "0.0.0.0"
    -- agent 向けの指示書はサイトの source ではない. CLAUDE.md は .gitignore の対象で,
    -- AGENTS.md はその symlink なので, worktree では参照先の無い symlink になり,
    -- file の一覧を作る段階で生成が止まる.
  , ignoreFile = \path -> ignoreFile defaultConfiguration path
                       || takeFileName path `elem` ["AGENTS.md", "CLAUDE.md"]
                       || takeFileName path `elem` (if fixtures then ["docs", "_cache"] else ["fixtures", "_fixture_site", "_fixture_cache"])
  }

--------------------------------------------------------------------------------
feedConfiguration :: String -> FeedConfiguration
feedConfiguration title = FeedConfiguration
    { feedTitle       = "yakagika - " ++ title
    , feedDescription = "Personal blog of yakagika"
    , feedAuthorName  = "yakagika"
    -- 個人のメールアドレスは公開しない (2026-11-20 本人裁定). 空にすると Hakyll は
    -- authorEmail を未定義にし, templates/rss*.xml の $if(authorEmail)$ の行が出ない.
    , feedAuthorEmail = ""
    , feedRoot        = ""
    }

--------------------------------------------------------------------------------
-- | renderRss with local templates (templates/rss.xml, templates/rss-item.xml)
-- so the channel and item carry RSS 2.0 standard author elements
-- (<managingEditor>, <webMaster>, <author>) in addition to <dc:creator>.
renderCustomRss :: FeedConfiguration
                -> Context String
                -> [Item String]
                -> Compiler (Item String)
renderCustomRss feedConfig itemCtx items = do
    feedTpl <- loadBody "templates/rss.xml"
    itemTpl <- loadBody "templates/rss-item.xml"
    renderRssWithTemplates feedTpl itemTpl feedConfig itemCtx items


--------------------------------------------------------------------------------
-- | Hacky.
xelatex :: Item String -> Compiler (Item TmpFile)
xelatex item = do
    TmpFile texPath <- newTmpFile "xelatex.tex"
    let tmpDir  = takeDirectory texPath
        pdfPath = replaceExtension texPath "pdf"

    unsafeCompiler $ do
        writeFile texPath $ itemBody item
        _ <- Process.system $ unwords ["xelatex", "-halt-on-error",
            "-output-directory", tmpDir, texPath, ">/dev/null", "2>&1"]
        return ()

    makeItem $ TmpFile pdfPath


--------------------------------------------------------------------------------
pdfToPng :: Item TmpFile -> Compiler (Item TmpFile)
pdfToPng item = do
    let TmpFile pdfPath = itemBody item
        pngPath         = replaceExtension pdfPath "png"
    unsafeCompiler $ do
        _ <- Process.system $ unwords
            ["convert", "-density", "150", "-quality", "90", pdfPath, pngPath]
        return ()
    makeItem $ TmpFile pngPath


--------------------------------------------------------------------------------
photographCtx :: Context String
photographCtx = mconcat
    [ dateField "date" "%Y-%m-%d"
    , metadataField
    ]


--------------------------------------------------------------------------------
-- | Home の Blog の欄から外す記事 (featured: false) を除く.
notHidden :: MonadMetadata m => [Item a] -> m [Item a]
notHidden = filterM $ \item -> do
    val <- getMetadataField (itemIdentifier item) "featured"
    pure $ val /= Just "false"


--------------------------------------------------------------------------------
filterM :: Monad m => (a -> m Bool) -> [a] -> m [a]
filterM p = mapM (\x -> (,) x <$> p x) >=> pure . map fst . filter snd

--------------------------------------------------------------------------------
chapterNavigationContext :: Maybe FilePath -> Maybe FilePath -> Context a
chapterNavigationContext prev next =
    boolField "hasChapterNavigation" (const (isJust prev || isJust next))

-- | Look up the title of a chapter by its filename (e.g. "fp1.html" -> "Ch1 ...")
getChapterTitle :: Maybe String -> Compiler String
getChapterTitle Nothing     = return ""
getChapterTitle (Just file) = do
    mIdent <- chapterFileToIdentifier file
    case mIdent of
        Nothing    -> return ""
        Just ident -> fromMaybe "" <$> getMetadataField ident "title"

--------------------------------------------------------------------------------
-- | Resolve a chapter filename (e.g. "fp1.html") to the lecture source
-- Identifier, searching all subfolders under lectures/ by basename.
chapterFileToIdentifier :: String -> Compiler (Maybe Identifier)
chapterFileToIdentifier file = do
    let baseName = takeBaseName file
    matches <- getMatches "lectures/**.md"
    return $ find (\i -> takeBaseName (toFilePath i) == baseName) matches

--------------------------------------------------------------------------------
-- | Walk backward via previousChapter to find the first chapter of a series
-- Stops if the referenced chapter file doesn't exist
findFirstChapter :: Identifier -> Compiler Identifier
findFirstChapter ident = do
    prev <- getMetadataField ident "previousChapter"
    case prev of
        Nothing -> return ident
        Just p  -> do
            mPrevIdent <- chapterFileToIdentifier p
            case mPrevIdent of
                Nothing        -> return ident
                Just prevIdent -> do
                    prevTitle <- getMetadataField prevIdent "title"
                    case prevTitle of
                        Nothing -> return ident  -- broken link
                        Just _  -> findFirstChapter prevIdent

--------------------------------------------------------------------------------
-- | Walk forward via nextChapter collecting (filename, title, identifier)
-- Stops if the referenced chapter doesn't exist (no title found)
collectForward :: Identifier -> Compiler [(String, String, Identifier, Bool)]
collectForward ident = do
    title <- getMetadataField ident "title"
    case title of
        Nothing -> return []  -- chapter file doesn't exist
        Just t  -> do
            let file    = toFilePath ident
                urlFile = replaceExtension (takeFileName file) "html"
            open <- isOpen ident
            next <- getMetadataField ident "nextChapter"
            rest <- case next of
                Nothing -> return []
                Just n  -> do
                    mNextIdent <- chapterFileToIdentifier n
                    case mNextIdent of
                        Nothing        -> return []
                        Just nextIdent -> collectForward nextIdent
            return $ (urlFile, t, ident, open) : rest

--------------------------------------------------------------------------------
-- | Build the full chapter series containing the given lecture
buildSeries :: Identifier -> Compiler [(String, String, Identifier, Bool)]
buildSeries ident = do
    start <- findFirstChapter ident
    collectForward start

--------------------------------------------------------------------------------
-- | Render the chapter series as an HTML list with current chapter marked
renderSeriesHtml :: Identifier -> [(String, String, Identifier, Bool)] -> String
renderSeriesHtml curIdent chapters =
    "<ul class=\"toc-root\">" ++
    concatMap renderOne chapters ++
    "</ul>"
  where
    renderOne (url, title, ident, open) =
        let currentClass = if ident == curIdent then " current" else ""
            draftClass   = if open then "" else " draft"
            label        = escapeHtmlChars title
            link         = if open
                             then "<a href=\"" ++ url ++ "\">" ++ label ++ "</a>"
                             else "<span class=\"draft-title\">" ++ label ++
                                  "</span> <span class=\"badge badge-draft\">準備中</span>"
        in "<li class=\"toc-item toc-series-item" ++ currentClass ++ draftClass ++ "\">" ++
           "<div class=\"toc-row\">" ++
           "<span class=\"toc-toggle\">▾</span>" ++
           link ++
           "</div>" ++
           "<ul class=\"toc-sublist\"></ul>" ++
           "</li>"

escapeHtmlChars :: String -> String
escapeHtmlChars = concatMap f
  where
    f '<' = "&lt;"
    f '>' = "&gt;"
    f '&' = "&amp;"
    f '"' = "&quot;"
    f c   = [c]
