-- | ページの更新日を git の最終 commit 日から作る. sitemap の lastmod, 記事と講義の
-- 「更新:」, 構造化データの dateModified に使う.
--
-- ファイルの更新時刻 (mtime) は checkout や worktree での build で変わり,
-- 全ページが build の日の日付になる. commit 日は checkout し直しても変わらない.
-- commit されていないファイル (と git の外での build) は, mtime に戻る.
module CommitDates (CommitDates, readCommitDates, modifiedDate) where

import qualified Data.Map.Strict as M
import           Data.Time.Format (defaultTimeLocale, formatTime)
import           Hakyll (Compiler, fromFilePath, getItemModificationTime)
import           System.Exit (ExitCode(..))
import qualified System.Process as Process

-- | ファイルのパス (repo の root から) → 最終 commit 日 (YYYY-MM-DD).
type CommitDates = M.Map FilePath String

-- | ページの元になるディレクトリの履歴を 1 回の git log で読む.
-- git log は新しい commit から並ぶので, 各パスで最初に現れた日付が最終 commit 日.
readCommitDates :: IO CommitDates
readCommitDates = do
    (code, out, _) <- Process.readProcessWithExitCode "git"
        ([ "log", "--format=%x00%cs", "--name-only", "--" ] ++ sources) ""
    pure $ case code of
        ExitSuccess -> parse out
        _           -> M.empty
  where
    sources = ["posts", "lectures", "fields", "courses", "pages", "fixtures"]
    parse = go "" M.empty . lines
    go _ acc [] = acc
    go date acc (l : ls) = case l of
        '\0' : d -> go d acc ls
        ""       -> go date acc ls
        path     -> go date (M.insertWith (\_ old -> old) path date acc) ls

-- | ソースのパスの更新日. commit 日が無ければ mtime.
modifiedDate :: CommitDates -> FilePath -> Compiler String
modifiedDate dates path = case M.lookup path dates of
    Just date -> pure date
    Nothing   -> formatTime defaultTimeLocale "%Y-%m-%d" <$> getItemModificationTime (fromFilePath path)
