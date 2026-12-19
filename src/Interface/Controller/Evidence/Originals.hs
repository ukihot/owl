module Interface.Controller.Evidence.Originals (runOriginals) where

import Data.Foldable (toList)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import Data.UUID.Types (UUID)
import System.Environment (lookupEnv)
import System.IO (hFlush, hIsTerminalDevice, stderr, stdin)

import Data.ByteArray qualified as BA
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.UUID.Types qualified as UUID

import Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Domain.Book (bookEvidence, bookStorage)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Domain.Shared.IdResolution (ResolutionResult (..), displayIdAmong, resolveId)
import Domain.Shared.Money (Currency (..), Money (..))
import Infrastructure.OpenBook
import Interface.Catalog.Cli.Originals
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName, yesNoTokens)
import Interface.Cli (OriginalAction (..))
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Evidence.Search (presentOriginal)
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


runOriginals
    :: Language
    -> FilePath
    -- ^ hushway の実行ファイル（走査で使う）
    -> KeyStore
    -> UUID
    -> FilePath
    -> Maybe FilePath
    -> OriginalAction
    -> IO Outcome
runOriginals lang exe keys peer root directory action =
    openBook keys peer (declaredUser defaultActorName) root >>= \case
        Left err -> pure (failure (NotSaved err))
        Right b
            | isNothing (openedRepository b) -> pure (failed [noBookText lang])
            | otherwise -> run b
    where
        failure err = Outcome (presentFailure lang plainLabels err) 4
        failed lines' = Outcome (Notice Failed lines') 4
        done lines' = Outcome (Notice Succeeded lines') 0
        problem = \case
            CommitFailed err -> failure err
            AlreadyRegistered (Id key) -> failed [alreadyAddedText lang, UUID.toText key]
            NoLocation -> failed [noLocationText lang]
            StorageProblem err -> failed [storageErrorText lang err, checkDiskText lang]
            KeyUnavailable -> failed [errKeyUnavailableText lang]
            BadStorageConfig -> failed [errStorageConfigText lang]
            InvalidPeriod -> failed [errInvalidPeriodText lang]
            OutputMismatch -> failed [errOutputMismatchText lang]
        status = \case
            Refreshed -> staleIndexText lang
            Unavailable -> noIndexText lang
            Rebuilt -> indexCreatedText lang
            CurrentIndex -> currentIndexText lang
        run b = case action of
            AddElectronic file day total name -> do
                let
                    fields =
                        E.noDocumentFields {
                            E.dfTransactionDate = Just day
                            , E.dfAmount = Just (Money JPY total)
                            , E.dfCounterpartyName = Just name
                            }
                outcome <- importOriginal b disk file fields
                pure
                    ( either
                        problem
                        (\(saved, e) -> done [displayEvidenceIn (bookEvidence (openedState saved)) e])
                        outcome
                    )
            SearchElectronic query -> do
                (fresh, ids) <- searchOriginals b query
                now <- getCurrentTime
                pure
                    ( done
                        ( [status fresh | fresh `elem` [Refreshed, Unavailable]]
                            <> (count ids : concatMap (presentOriginal lang now state) ids)
                        )
                    )
            RebuildIndex -> do
                result <- rebuildIndex b
                pure (if result == Unavailable then failed [checkDiskText lang] else done [status result])
            AddStorage kind dir -> do
                result <- registerDisk b kind dir
                pure (either problem (\(_, key) -> done [displayIdAmong (key : stores) key]) result)
            AddNas isNfs server share dir -> do
                result <-
                    registerNas
                        b
                        (if isNfs then Nfs else Smb)
                        server
                        share
                        dir
                pure (either problem (\(_, key) -> done [displayIdAmong (key : stores) key]) result)
            AddS3 endpoint region bucket prefix -> case mkS3Config endpoint region bucket prefix of
                Left _ -> pure (failed [errStorageConfigText lang])
                Right config -> do
                    keyId <- lookupEnv "OWL_S3_ACCESS_KEY_ID"
                    secret <- lookupEnv "OWL_S3_SECRET_ACCESS_KEY"
                    case (keyId, secret) of
                        (Just keyId', Just secret')
                            | not (null keyId') && not (null secret') -> do
                                result <-
                                    registerS3
                                        b
                                        config
                                        ( S3Credentials
                                            (T.pack keyId')
                                            (BA.convert (TE.encodeUtf8 (T.pack secret')))
                                        )
                                pure
                                    ( either
                                        problem
                                        (\(_, key) -> done [displayIdAmong (key : stores) key])
                                        result
                                    )
                        _ -> pure (failed [s3CredentialsMissingText lang])
            PutStorage evidence storage ->
                case (traverse (resolveEvidence (bookEvidence state)) evidence, traverse resolveStorage storage) of
                    (Right (Just e), Just (Just s)) -> do
                        result <- putOriginalToS3 b disk e s
                        pure (either problem (const (done [putDoneText lang])) result)
                    _ -> pure (failed [badReferenceText lang])
            ScanStorageAction storage force ->
                case traverse resolveStorage storage of
                    Just (Just s) -> do
                        result <- scanOriginals exe keys peer b s disk force
                        pure case result of
                            Left err -> problem err
                            Right report -> presentScan state report
                    _ -> pure (failed [badReferenceText lang])
            ListStorage ->
                pure
                    ( done
                        [ T.unwords
                            [ displayIdAmong stores (S.storageId p)
                            , providerText lang (S.providerType (S.storageInput p))
                            , T.unwords (map (operationText lang) (toList (S.capabilities (S.storageInput p))))
                            ]
                        | p <- providers
                        ]
                    )
            VerifyElectronic evidence storage -> case (traverse (resolveEvidence (bookEvidence state)) evidence, traverse resolveStorage storage) of
                (Right e, Just s) -> do
                    results <-
                        verifySelected
                            b
                            disk
                            e
                            s
                            (\(Id key) result -> TIO.hPutStrLn stderr (T.unwords [UUID.toText key, verifyResultText lang result]))
                    pure (either problem (report . snd) results)
                _ -> pure (failed [badReferenceText lang])
            ExportElectronic start end out -> do
                TIO.hPutStrLn stderr (T.unwords [confirmOriginalsText lang, T.show start, T.show end, T.pack out])
                hFlush stderr
                terminal <- hIsTerminalDevice stdin
                confirmed <-
                    if terminal then (== Just True) . (`lookup` yesNoTokens) . T.strip <$> TIO.getLine else pure False
                if not confirmed
                    then pure (failed [cancelledExportText lang])
                    else do
                        results <- exportOriginals b disk start end out
                        pure (either problem (report . snd) results)
            where
                disk = fromMaybe (defaultDisk b) directory
                state = openedState b
                providers = S.findAllStorage (bookStorage state)
                stores = map S.storageId providers
                resolveStorage text = case resolveId text stores of
                    Resolved key -> Just key
                    _ -> Nothing
        count :: [a] -> Text
        count rows = T.unwords [rowsLabelText lang, T.show (length rows)]
        presentScan state report = case scanOutcome report of
            WaitingForLease -> Outcome (Notice Failed [scanWaitingText lang]) 4
            kind ->
                done
                    ( [scanDespiteText lang | kind == ScannedDespiteLease]
                        <> [ scanDoneText
                                lang
                                (scanCandidates report)
                                (length (scanIdentified report))
                                (scanRecorded report)
                                (scanSkipped report)
                           ]
                        <> [scanTruncatedText lang | scanTruncated report]
                        <> [ T.unwords [displayEvidenceIn (bookEvidence state) e, locator]
                           | (e, locator) <- scanIdentified report
                           ]
                    )
        report results = case [ T.unwords [T.show i, verifyResultText lang result]
                              | (i, result) <- zip [1 :: Int ..] results
                              , result /= S.Passed
                              ] of
            [] -> done [verifiedRowsText lang, count results]
            failures -> failed (checkResultText lang : count results : failures)
