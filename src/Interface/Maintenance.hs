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
import Interface.Catalog.Cli.Maintenance
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultCurrency, defaultTimeZone)
import Interface.Cli (Invocation (..))
import Interface.Preferences (loadLanguage)
import Interface.Presenter.Book.Maintenance
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))


-- | この端末（@peer@、鍵の置き場 @keys@）として実行する。画面を開く起動（'OpenTui'）は何もせず成功を返す。
runMaintenance :: KeyStore -> UUID -> Invocation -> IO ExitCode
runMaintenance keys peer invocation = do
    lang <- loadLanguage
    now <- getCurrentTime
    outcome <- case invocation of
        OpenTui _ -> pure Nothing
        InitBook book options -> Just <$> initBook lang keys peer book options
        MigrateBook book dry -> Just <$> runMigration lang keys peer book dry
        RecoverBook book -> Just <$> runRecovery lang keys peer book
        RotateKeysBook book -> Just <$> runRotation lang keys peer book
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
    Nothing -> pure (failed (initMissingOptionsText lang))
    Just input -> do
        terminal <- (&&) <$> hIsTerminalDevice stdin <*> hIsTerminalDevice stderr
        if not terminal
            then pure (failed (terminalRequiredConfirmText lang))
            else do
                createDirectoryIfMissing True root
                initializeBook keys root peer (confirmRecovery lang) >>= \case
                    Left e -> pure (Outcome (presentFailure lang plainLabels (NotSaved e)) 1)
                    Right () ->
                        openBook keys peer (User (cbEntityName input)) root >>= \case
                            Left e -> pure (Outcome (presentFailure lang plainLabels (NotSaved e)) 1)
                            Right opened ->
                                runUseCase opened (\env state -> createBook env state input) >>= \case
                                    Left _ -> pure (failed (createBookFailedText lang))
                                    Right _ -> pure (Outcome (Notice Succeeded [bookCreatedText lang]) 0)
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
                    defaultCurrency
                    defaultTimeZone
                    start
                    (addDays (-1) (addGregorianYearsClip 1 start))
                    (OfficeRequest office Nothing address openedOn)
                )
        failed message = Outcome (Notice Failed [message]) 1


confirmRecovery :: Language -> RecoveryCode -> IO Bool
confirmRecovery lang code = do
    TIO.hPutStrLn stderr (recoveryWriteDownText lang)
    displayRecoveryCode stderr code
    TIO.hPutStrLn stderr (recoveryConfirmPromptText lang)
    hFlush stderr
    first <- TE.encodeUtf8 <$> TIO.getLine
    second <- TE.encodeUtf8 <$> TIO.getLine
    pure (confirmWord 5 first code && confirmWord 18 second code)


runMigration :: Language -> KeyStore -> UUID -> FilePath -> Bool -> IO Outcome
runMigration lang keys peer root dry = do
    terminal <- (&&) <$> hIsTerminalDevice stdin <*> hIsTerminalDevice stderr
    if dry || terminal
        then
            migrateBook keys root peer dry (confirmRecovery lang) >>= \case
                Left e -> pure (Outcome (presentFailure lang plainLabels (NotSaved e)) 1)
                Right count ->
                    pure
                        ( Outcome
                            ( Notice
                                Succeeded
                                [(if dry then migrationCheckedText else migrationDoneText) lang count]
                            )
                            0
                        )
        else pure (Outcome (Notice Failed [terminalRequiredConfirmText lang]) 1)


runRecovery :: Language -> KeyStore -> UUID -> FilePath -> IO Outcome
runRecovery lang keys peer root = do
    terminal <- hIsTerminalDevice stdin
    if not terminal
        then pure (Outcome (Notice Failed [terminalRequiredInputText lang]) 1)
        else do
            TIO.hPutStrLn stderr (recoveryInputPromptText lang)
            input <- bracket (hGetEcho stdin) (hSetEcho stdin) \_ -> do
                hSetEcho stdin False
                BS.hGetLine stdin
            case readRecoveryCode input of
                Left _reason -> pure (Outcome (Notice Failed [recoveryCodeUnreadableText lang]) 1)
                Right code ->
                    recoverBookKeys keys root peer code >>= \case
                        Left e -> pure (Outcome (presentFailure lang plainLabels (NotSaved e)) 1)
                        Right () ->
                            checkBook keys peer root >>= \case
                                Left e -> pure (Outcome (presentFailure lang plainLabels (NotSaved e)) 1)
                                Right checked -> pure (Outcome (Notice Succeeded [recoveredVerifiedText lang (checkedTxs checked)]) 0)


runRotation :: Language -> KeyStore -> UUID -> FilePath -> IO Outcome
runRotation lang keys peer root = do
    terminal <- hIsTerminalDevice stdin
    if not terminal
        then pure (Outcome (Notice Failed [terminalRequiredInputText lang]) 1)
        else do
            TIO.hPutStrLn stderr (recoveryInputPromptText lang)
            input <- bracket (hGetEcho stdin) (hSetEcho stdin) \_ -> do
                hSetEcho stdin False
                BS.hGetLine stdin
            case readRecoveryCode input of
                Left _reason -> pure (Outcome (Notice Failed [recoveryCodeUnreadableText lang]) 1)
                Right code ->
                    rotateBookKeys keys root peer code >>= \case
                        Left e -> pure (Outcome (presentFailure lang plainLabels (NotSaved e)) 1)
                        Right version ->
                            pure
                                ( Outcome
                                    ( Notice
                                        Succeeded
                                        [keysRotatedText lang (fromIntegral version)]
                                    )
                                    0
                                )
