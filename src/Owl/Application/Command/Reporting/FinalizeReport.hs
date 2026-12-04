-- | 報告の確定（FR-RPT-016）。帳簿の現在の Tx を基準とし、同じ基準で同じ仕様の報告は二度作らない（FR-RPT-017）。
module Owl.Application.Command.Reporting.FinalizeReport
    ( finalizeReport
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Reporting.FinalizeReport
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayReportIn, resolveReport)
import Owl.Application.Port.Resolve.Value (resolveDateRange, resolveReason)
import Owl.Domain.Book (BookCommand (..), BookError (..), BookState, bookHead, bookReports)
import Owl.Domain.Reporting
    ( ReportEdition (..)
    , ReportLineage (..)
    , ReportRange (..)
    , ReportSpec (..)
    , ReportStatus (..)
    , currentSpecificationVersion
    , finalizedStatement
    , findReport
    , originalEdition
    , statementStatus
    )


finalizeReport
    :: CommandEnv
    -> BookState
    -> FinalizeReportRequest
    -> Either AppError (Committed FinalizeReportResponse)
finalizeReport env state request = do
    range <- requested $ case frRange request of
        AsOf date -> pure (AsOfDay date)
        Between start end -> During <$> resolved (resolveDateRange start end)
    lineage <- requested $ case frReplaces request of
        Nothing -> pure Original
        Just (ref, why) ->
            Replaces
                <$> resolved (resolveReport (bookReports state) ref)
                <*> resolved (resolveReason "reason" why)
    at <- maybe (Left (Rejected [BookNotCreated])) Right (bookHead state)
    let
        edition =
            ReportEdition
                (fromMaybe (reportTitle (originalEdition (frKind request))) (frTitle request))
                (frNotes request)
                lineage
        specification =
            ReportSpec
                { reportKind = frKind request
                , reportRange = range
                , reportBasis = frBasis request
                , reportAt = at
                , specificationVersion = currentSpecificationVersion
                }
    committed <- commitCommands env state (FinalizeReport report specification edition :| [])
    pure $
        respond committed $ \after ->
            FinalizeReportResponse
                (displayReportIn (bookReports after) report)
                (maybe Provisional (statementStatus . finalizedStatement) (findReport report (bookReports after)))
    where
        report = freshId 1 env
