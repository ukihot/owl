{- | @git@ コマンドの呼び出し（設計書 accounting-change-design §6.4）。

Git は保存の履歴だけを担い、再生の順序には使わない。Git の統合（merge commit）は会計上の統合ではない。
利用者の Git の設定（作者・署名）をそのまま使う。
-}
module Owl.Infrastructure.Git
    ( GitError (..)
    , commitPaths
    , trackedTxFiles
    )
where

import Control.Exception (IOException, try)
import System.Exit (ExitCode (..))
import System.FilePath (normalise)
import System.Process (readProcessWithExitCode)


data GitError
    = -- | git が見つからない・起動できない
      GitUnavailable String
    | -- | 引数・終了コード・標準エラー
      GitFailed [String] Int String
    deriving stock (Eq, Show)


-- | 指定したファイルだけをステージしてコミットする（ほかの変更は巻き込まない）。
commitPaths :: FilePath -> [FilePath] -> String -> IO (Either GitError ())
commitPaths root paths message = do
    added <- git root ("add" : "--" : paths)
    case added of
        Left e -> pure (Left e)
        Right _ -> fmap (const ()) <$> git root (["commit", "--quiet", "-m", message, "--"] <> paths)


-- | HEAD のツリーにある Tx ファイル（帳簿のルートからの相対パス）。末端の消失の検出に使う（CHK-INT-04）。
trackedTxFiles :: FilePath -> IO (Either GitError [FilePath])
trackedTxFiles root = fmap (map normalise . lines) <$> git root ["ls-tree", "-r", "--name-only", "HEAD", "--", "tx"]


git :: FilePath -> [String] -> IO (Either GitError String)
git root args = do
    result <- try @IOException (readProcessWithExitCode "git" ("-C" : root : args) "")
    pure case result of
        Left e -> Left (GitUnavailable (show e))
        Right (ExitSuccess, out, _) -> Right out
        Right (ExitFailure code, _, err) -> Left (GitFailed args code err)
