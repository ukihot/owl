{- | 外部明細の取込（FR-IMP-001）。取込元のファイルは証憑として登録し（同じ内容の登録済み証憑があればそれを使う）、
各行を観測情報として記録する。読めない行は取込全体を拒否せず、結果に行番号と内容を残す（FR-IMP-004）。
-}
module Owl.Application.Command.Ingestion.ImportStatement
    ( importStatement
    )
where

import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Ingestion.ImportStatement
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (resolveEvidenceInput)
import Owl.Application.Port.Resolve.Reference
    ( displayEvidenceIn
    , displayImportIn
    , displayObservationIn
    , resolveProfile
    )
import Owl.Application.Port.Resolve.Value (resolveAccount, resolveDateRange)
import Owl.Domain.Book (BookCommand (..), BookState, bookChart, bookEvidence, bookIngestion)
import Owl.Domain.Ingestion
    ( ImportResult (..)
    , IngestionCommand (..)
    , batchResult
    , batchSource
    , findBatchObservations
    , findImport
    , observationId
    , observationRow
    )


importStatement
    :: CommandEnv
    -> BookState
    -> ImportStatementRequest
    -> Either AppError (Committed ImportStatementResponse)
importStatement env state request = do
    (input, profile, account, coverage) <-
        requested
            ( (,,,)
                <$> resolveEvidenceInput artifact (envActor env) (envRecordedAt env) (isFile request)
                <*> resolved (resolveProfile (bookIngestion state) (isProfile request))
                <*> resolved (resolveAccount (bookChart state) (isAccount request))
                <*> traverse (resolved . uncurry resolveDateRange) (isCoverage request)
            )
    let
        rows = zip [freshId (3 + n) env | n <- [1 ..]] (isRows request)
    committed <-
        commitCommands env state $
            WriteIngestion
                (ImportStatement batch evidence input profile account coverage (isHeaders request) rows)
                :| []
    pure $
        respond committed $ \after ->
            let
                ingestion = bookIngestion after
                imported = findImport batch ingestion
            in
                ImportStatementResponse
                    { responseImport = displayImportIn ingestion batch
                    , responseImportEvidence = foldMap (displayEvidenceIn (bookEvidence after) . batchSource) imported
                    , responseImportResult = maybe (ImportResult 0 0 0 0 0 []) batchResult imported
                    , responseObservations =
                        map
                            (displayObservationIn ingestion . observationId)
                            (sortOn observationRow (findBatchObservations batch ingestion))
                    }
    where
        batch = freshId 1 env
        evidence = freshId 2 env
        artifact = freshId 3 env
