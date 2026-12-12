{- | 画面を開かないサブコマンドの実行（@owl check@・@unlock@・@backup@・@restore@）：基盤層の操作を呼び、
結果を利用者が選んだ言語で示して、終了コード（11.6）を返す。業務規則を持たない。
-}
module Interface.Maintenance
    ( runMaintenance
    )
where

import Control.Exception (bracket)
import Data.Foldable (traverse_)
import Data.Time.Calendar (addDays, addGregorianYearsClip)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.IO (hFlush, hGetEcho, hIsTerminalDevice, hSetEcho, stderr, stdin, stdout)
import Text.Read (readMaybe)

import Data.ByteString.Char8 qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO

import Application.Command.Book.CreateBook (createBook)
import Application.Port.Book.CreateBook (CreateBookRequest (..))
import Application.Port.Resolve.Input (OfficeRequest (..))
import Domain.Book.Settings (EntityKind (SoleProprietor))
import Domain.Shared.Actor (Actor (User))
import Infrastructure.OpenBook
import Interface.Cli (Invocation (..))
import Interface.Preferences
    ( Preferences (..)
    , defaultPreferences
    , loadPreferences
    , preferencesFile
    )
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Maintenance
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))


-- | この端末（@peer@、鍵の置き場 @keys@）として実行する。画面を開く起動（'OpenTui'）は何もせず成功を返す。
runMaintenance :: KeyStore -> UUID -> Invocation -> IO ExitCode
runMaintenance keys peer invocation = do
    lang <-
        prefLanguage . either (const defaultPreferences) id <$> (preferencesFile >>= loadPreferences)
    now <- getCurrentTime
    outcome <- case invocation of
        OpenTui _ -> pure Nothing
        InitBook book options -> Just <$> initBook lang keys peer book options
        MigrateBook book dry -> Just <$> runMigration keys peer book dry
        RecoverBook book -> Just <$> runRecovery keys peer book
        RotateKeysBook book -> Just <$> runRotation keys peer book
        CheckBook book -> Just . presentCheck lang <$> checkBook keys peer book
        UnlockBook book -> Just . presentUnlock lang <$> unlockBook book
        BackupBook book dest originals -> Just . presentBackup lang <$> backupBook keys book peer originals dest now
        VerifyBackup path -> Just . presentVerify lang <$> verifyBackup path
        RestoreBook from to -> Just . presentRestore lang <$> restoreBook keys from to peer
    case outcome of
        Nothing -> pure ExitSuccess
        Just (Outcome notice code) -> do
            traverse_
                (TIO.hPutStrLn (if noticeTone notice == Succeeded then stdout else stderr))
                (noticeLines notice)
            pure (if code == 0 then ExitSuccess else ExitFailure code)


initBook :: Language -> KeyStore -> UUID -> FilePath -> [(String, String)] -> IO Outcome
initBook lang keys peer root options = case request of
    Nothing -> pure (failed "帳簿名、事業者名、会計年度開始日、初回拠点の情報を指定してください。")
    Just input -> do
        terminal <- (&&) <$> hIsTerminalDevice stdin <*> hIsTerminalDevice stderr
        if not terminal
            then pure (failed "復旧コードの確認には端末が必要です。")
            else do
                createDirectoryIfMissing True root
                initializeBook keys root peer confirmRecovery >>= \case
                    Left e -> pure (Outcome (presentFailure lang plainLabels (NotSaved e)) 1)
                    Right () ->
                        openBook keys peer (User (cbEntityName input)) root >>= \case
                            Left e -> pure (Outcome (presentFailure lang plainLabels (NotSaved e)) 1)
                            Right opened ->
                                runUseCase opened (\env state -> createBook env state input) >>= \case
                                    Left _ -> pure (failed "帳簿を作成できませんでした。")
                                    Right _ -> pure (Outcome (Notice Succeeded ["帳簿を作成しました。"]) 0)
    where
        field key = T.pack <$> lookup key options
        request = do
            name <- field "--name"
            entity <- field "--entity"
            start <- lookup "--fy-start" options >>= readMaybe
            office <- field "--office-name"
            address <- field "--office-address"
            openedOn <- lookup "--office-opened-on" options >>= readMaybe
            pure
                ( CreateBookRequest
                    name
                    entity
                    SoleProprietor
                    "JPY"
                    "Asia/Tokyo"
                    start
                    (addDays (-1) (addGregorianYearsClip 1 start))
                    (OfficeRequest office Nothing address openedOn)
                )
        failed message = Outcome (Notice Failed [message]) 1


confirmRecovery :: RecoveryCode -> IO Bool
confirmRecovery code = do
    TIO.hPutStrLn stderr "復旧コードを書き留めてください。すべての端末とこのコードを失うと、帳簿を復号できません。"
    displayRecoveryCode stderr code
    TIO.hPutStrLn stderr "\n6 番目と 19 番目の語を、1 行に 1 語ずつ入力してください。"
    hFlush stderr
    first <- TE.encodeUtf8 <$> TIO.getLine
    second <- TE.encodeUtf8 <$> TIO.getLine
    pure (confirmWord 5 first code && confirmWord 18 second code)


runMigration :: KeyStore -> UUID -> FilePath -> Bool -> IO Outcome
runMigration keys peer root dry = do
    terminal <- (&&) <$> hIsTerminalDevice stdin <*> hIsTerminalDevice stderr
    if dry || terminal
        then
            migrateBook keys root peer dry confirmRecovery >>= \case
                Left e -> pure (Outcome (Notice Failed [T.pack (show e)]) 1)
                Right count ->
                    let
                        summary = if dry then "移行元を検査した Tx の数" else "移行した Tx の数"
                    in
                        pure (Outcome (Notice Succeeded [summary <> " " <> T.show count]) 0)
        else pure (Outcome (Notice Failed ["復旧コードの確認には端末が必要です。"]) 1)


runRecovery :: KeyStore -> UUID -> FilePath -> IO Outcome
runRecovery keys peer root = do
    terminal <- hIsTerminalDevice stdin
    if not terminal
        then pure (Outcome (Notice Failed ["復旧コードの入力には端末が必要です。"]) 1)
        else do
            TIO.hPutStrLn stderr "復旧コードの 24 語を 1 行で入力してください。"
            input <- bracket (hGetEcho stdin) (hSetEcho stdin) \_ -> do
                hSetEcho stdin False
                BS.hGetLine stdin
            case readRecoveryCode input of
                Left reason -> pure (Outcome (Notice Failed [T.pack reason]) 1)
                Right code ->
                    recoverBookKeys keys root peer code >>= \case
                        Left e -> pure (Outcome (Notice Failed [T.pack (show e)]) 1)
                        Right () ->
                            checkBook keys peer root >>= \case
                                Left e -> pure (Outcome (Notice Failed [T.pack (show e)]) 1)
                                Right checked -> pure (Outcome (Notice Succeeded ["復旧した鍵で検証した Tx の数 " <> T.show (checkedTxs checked)]) 0)



runRotation :: KeyStore -> UUID -> FilePath -> IO Outcome
runRotation keys peer root = do
    terminal <- hIsTerminalDevice stdin
    if not terminal
        then pure (Outcome (Notice Failed ["復旧コードの入力には端末が必要です。"]) 1)
        else do
            TIO.hPutStrLn stderr "復旧コードの 24 語を 1 行で入力してください。"
            input <- bracket (hGetEcho stdin) (hSetEcho stdin) \_ -> do
                hSetEcho stdin False
                BS.hGetLine stdin
            case readRecoveryCode input of
                Left reason -> pure (Outcome (Notice Failed [T.pack reason]) 1)
                Right code ->
                    rotateBookKeys keys root peer code >>= \case
                        Left e -> pure (Outcome (Notice Failed [T.pack (show e)]) 1)
                        Right version ->
                            pure
                                ( Outcome
                                    ( Notice
                                        Succeeded
                                        [ "データ暗号化鍵を更新しました（新しい版 "
                                            <> T.show version
                                            <> "）。古い記録は古い版の鍵でそのまま読めます。"
                                        ]
                                    )
                                    0
                                )
