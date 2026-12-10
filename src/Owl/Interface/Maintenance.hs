{- | 画面を開かないサブコマンドの実行（@owl check@・@unlock@・@backup@・@restore@）：基盤層の操作を呼び、
結果を利用者が選んだ言語で示して、終了コード（11.6）を返す。業務規則を持たない。
-}
module Owl.Interface.Maintenance
    ( runMaintenance
    )
where

import Data.Foldable (traverse_)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import System.Exit (ExitCode (..))
import System.IO (stderr, stdout)

import Data.Text.IO qualified as TIO

import Owl.Infrastructure.OpenBook
import Owl.Interface.Cli (Invocation (..))
import Owl.Interface.Preferences
    ( Preferences (..)
    , defaultPreferences
    , loadPreferences
    , preferencesFile
    )
import Owl.Interface.Presenter.Book.Maintenance
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


-- | この端末（@peer@）として実行する。画面を開く起動（'OpenTui'）は何もせず成功を返す。
runMaintenance :: UUID -> Invocation -> IO ExitCode
runMaintenance peer invocation = do
    lang <-
        prefLanguage . either (const defaultPreferences) id <$> (preferencesFile >>= loadPreferences)
    now <- getCurrentTime
    outcome <- case invocation of
        OpenTui _ -> pure Nothing
        CheckBook book -> Just . presentCheck lang <$> checkBook peer book
        UnlockBook book -> Just . presentUnlock lang <$> unlockBook book
        BackupBook book dest originals -> Just . presentBackup lang <$> backupBook book peer originals dest now
        VerifyBackup path -> Just . presentVerify lang <$> verifyBackup path
        RestoreBook from to -> Just . presentRestore lang <$> restoreBook from to peer
    case outcome of
        Nothing -> pure ExitSuccess
        Just (Outcome notice code) -> do
            traverse_
                (TIO.hPutStrLn (if noticeTone notice == Succeeded then stdout else stderr))
                (noticeLines notice)
            pure (if code == 0 then ExitSuccess else ExitFailure code)
