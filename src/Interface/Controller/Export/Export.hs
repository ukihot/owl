{- | 外部形式への出力（@owl export@、設計書 10.4）。

帳簿を開き、範囲と参照を解決して読み取りモデル（'Query.Export'）から文書を作り、
基盤層で符号化して書き先か標準出力へ出す。業務規則は持たない。
平文であることと欠落は、書く前に標準エラーへ示す（FR-EXP-006）。
分岐した帳簿では現在の状態が定まらないため、時点の指定がない出力は拒否する。
-}
module Interface.Controller.Export.Export
    ( runExport
    )
where

import Data.Foldable (toList, traverse_)
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import System.IO (hSetBinaryMode, stderr, stdout)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text.IO qualified as TIO

import Application.Port.Resolve.Error (RequestError)
import Application.Port.Resolve.Reference
    ( resolveAccountAny
    , resolveCounterparty
    , resolveNodeRef
    , resolveReport
    , resolveTxId
    )
import Domain.Book
    ( BookState
    , TxHeader (..)
    , bookCounterparties
    , bookReports
    , bookYears
    , txParents
    )
import Domain.Period.FiscalYear
    ( PeriodId (..)
    , fiscalYears
    , periodEnd
    , periodId
    , periodStart
    , periods
    )
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id, Kind (..))
import Infrastructure.OpenBook
import Interface.Catalog.Export.Export
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName)
import Interface.Cli (ExportAction (..), ExportKindInput (..))
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Export.Export
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.Export
import Query.Traceability
    ( TraceProjection
    , projectTrace
    , projectionState
    )


runExport :: Language -> KeyStore -> UUID -> FilePath -> ExportAction -> IO Outcome
runExport lang keys peer root action =
    openBook keys peer (declaredUser defaultActorName) root >>= \case
        Left err -> pure (Outcome (presentFailure lang plainLabels (NotSaved err)) 4)
        Right book
            | isNothing (openedRepository book) ->
                pure (failed 4 [noBookText lang])
            | openedDiverged book && isNothing (exportAt action) ->
                pure (failed 1 [divergedText lang])
            | otherwise -> deliver lang root book action
    where
        failed code lines' = Outcome (Notice Failed lines') code


deliver :: Language -> FilePath -> OpenBook -> ExportAction -> IO Outcome
deliver lang root book action =
    case buildDocument lang book action of
        Left outcome -> pure outcome
        Right document -> do
            destination <- case exportOut action of
                Nothing -> pure (Right Nothing)
                Just out -> fmap Just <$> checkExportDestination root out
            case destination of
                Left err ->
                    pure
                        ( Outcome
                            (Notice Failed [presentExportFileError lang err])
                            4
                        )
                Right _ -> do
                    let
                        warnings = presentExportWarnings lang document
                        bytes = renderExport warnings document
                    traverse_ (TIO.hPutStrLn stderr) warnings
                    case exportOut action of
                        Nothing -> do
                            hSetBinaryMode stdout True
                            BS.hPut stdout bytes
                            pure (Outcome (Notice Succeeded []) 0)
                        Just out ->
                            writeExport root out bytes >>= \case
                                Left err ->
                                    pure
                                        ( Outcome
                                            (Notice Failed [presentExportFileError lang err])
                                            4
                                        )
                                Right () ->
                                    pure
                                        ( Outcome
                                            (Notice Succeeded [presentExportWritten lang out document])
                                            0
                                        )


buildDocument :: Language -> OpenBook -> ExportAction -> Either Outcome ExportDocument
buildDocument lang book action = do
    (state, projection) <- stateAt lang book action
    scope <- scopeOf lang state action
    case exportKind action of
        ExportJournal ->
            exportError lang (journalExport (exportFormat action) scope state)
        ExportReport -> do
            report <- traverse (resolve lang . resolveReport (bookReports state)) (exportTarget action)
            exportError lang (reportExport (exportFormat action) scope report state)
        ExportTrace -> do
            node <- traverse (resolve lang . resolveNodeRef state) (exportTarget action)
            trace <- needProjection lang projection
            pure (traceExport scope node trace)
        ExportAll -> do
            trace <- needProjection lang projection
            exportError lang (allExport scope state trace)
        ExportInspection -> do
            trace <- needProjection lang projection
            exportError lang (inspectionExport (exportFormat action) scope state trace)
        ExportHledger ->
            exportError lang (hledgerExport scope state)
        ExportAdvisor -> do
            document <- case exportTarget action of
                Nothing -> Right Nothing
                Just raw -> case parseAdvisorDocument raw of
                    Just parsed -> Right (Just parsed)
                    Nothing -> Left (Outcome (Notice Failed [badReferenceText lang raw]) 2)
            exportError lang (advisorExport (exportFormat action) scope document state)
    where
        resolve :: Language -> Either [RequestError] a -> Either Outcome a
        resolve language = either (Left . badReference language) Right
        badReference language errors =
            Outcome (Notice Failed [badReferenceText language (referenceOf errors)]) 2
        referenceOf _ = fromMaybeText (exportTarget action)
        fromMaybeText = maybe mempty id


exportError :: Language -> Either ExportError ExportDocument -> Either Outcome ExportDocument
exportError lang = either (Left . failure) Right
    where
        failure err = Outcome (Notice Failed [presentExportError lang err]) 1


needProjection :: Language -> Maybe TraceProjection -> Either Outcome TraceProjection
needProjection lang =
    maybe (Left (Outcome (Notice Failed [historyFailedText lang]) 4)) Right


{- | 時点の指定があればその Tx と祖先だけを再生し、なければ現在の状態を使う。
追跡情報と全体の出力では、関係に記録 Tx を刻むため常に射影を構築する。
-}
stateAt
    :: Language
    -> OpenBook
    -> ExportAction
    -> Either Outcome (BookState, Maybe TraceProjection)
stateAt lang book action = case exportAt action of
    Just raw -> do
        target <-
            either
                (const (Left (badReference raw)))
                Right
                (resolveTxId (map (txId . fst) history) raw)
        projection <- project (ancestorsOf target history)
        pure (projectionState projection, Just projection)
    Nothing
        | exportKind action `elem` [ExportTrace, ExportAll, ExportInspection] -> do
            projection <- project history
            pure (openedState book, Just projection)
        | otherwise -> pure (openedState book, Nothing)
    where
        history = openedTxHistory book
        badReference raw =
            Outcome (Notice Failed [badReferenceText lang raw]) 2
        project selected =
            either
                (const (Left (Outcome (Notice Failed [historyFailedText lang]) 4)))
                Right
                (projectTrace selected)


ancestorsOf
    :: Id 'KTx
    -> [(TxHeader, events)]
    -> [(TxHeader, events)]
ancestorsOf target history =
    [entry | entry@(header, _) <- history, txId header `Set.member` ancestors]
    where
        parents =
            Map.fromList [(txId header, txParents (txLink header)) | (header, _) <- history]
        ancestors = go (Set.singleton target) [target]
        go :: Set (Id 'KTx) -> [Id 'KTx] -> Set (Id 'KTx)
        go seen [] = seen
        go seen (next : rest) =
            let
                fresh =
                    [ parent
                    | parent <- Map.findWithDefault [] next parents
                    , Set.notMember parent seen
                    ]
            in
                go (foldr Set.insert seen fresh) (rest <> fresh)


scopeOf :: Language -> BookState -> ExportAction -> Either Outcome ExportScope
scopeOf lang state action = do
    (from, to) <- rangeOf
    account <-
        traverse
            (resolveWith (exportAccount action) . resolveAccountAny state)
            (exportAccount action)
    counterparty <-
        traverse
            ( resolveWith (exportCounterparty action)
                . resolveCounterparty (bookCounterparties state)
            )
            (exportCounterparty action)
    pure
        ExportScope {
            scopeFrom = from
            , scopeTo = to
            , scopeAccount = account
            , scopeCounterparty = counterparty
            }
    where
        resolveWith
            :: Maybe Text -> Either [RequestError] a -> Either Outcome a
        resolveWith raw = either (const (Left (badReference raw))) Right
        badReference raw =
            Outcome (Notice Failed [badReferenceText lang (maybe mempty id raw)]) 2
        rangeOf = case exportPeriod action of
            Nothing -> Right (exportFrom action, exportTo action)
            Just wanted ->
                case [ period
                     | year <- fiscalYears (bookYears state)
                     , period <- toList (periods year)
                     , periodId period == PeriodId wanted
                     ] of
                    period : _ ->
                        Right (Just (periodStart period), Just (periodEnd period))
                    [] ->
                        Left
                            ( Outcome
                                (Notice Failed [unknownPeriodText lang wanted])
                                2
                            )
