-- | 交付済みの報告版を修正した版の確定（FR-RPT-023〜025）。数値は元の版と判断の期間別影響額から作り、元の版は変えない。
module Owl.Application.Command.Reporting.AmendReport
    ( amendReport
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Reporting.AmendReport
import Owl.Application.Port.Resolve.Error (RequestError (..), resolved)
import Owl.Application.Port.Resolve.Reference (displayReportIn, resolveDecision, resolveReport)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookDecisions, bookReports)
import Owl.Domain.Reporting (ReportEdition (..), ReportLineage (..), finalizedEdition, findReport)
import Owl.Domain.Shared.Id (PolicyRef (..), mkPolicyId)


amendReport
    :: CommandEnv -> BookState -> AmendReportRequest -> Either AppError (Committed AmendReportResponse)
amendReport env state request = do
    target <- requested (resolved (resolveReport (bookReports state) (arReport request)))
    lineage <- requested $ case arAmendment request of
        RestateWith ds -> Restates target <$> decisions ds
        ApplyRetrospectively slug version ds ->
            RetrospectivelyApplies target
                <$> resolved (maybe (Left [MalformedReference slug]) (Right . (`PolicyRef` version)) (mkPolicyId slug))
                <*> decisions ds
        ReclassifyBecause why -> Reclassifies target <$> resolved (resolveReason "reason" why)
    let
        title =
            fromMaybe
                (maybe "" (reportTitle . finalizedEdition) (findReport target (bookReports state)))
                (arTitle request)
    committed <-
        commitCommands env state (AmendReport amended (ReportEdition title (arNotes request) lineage) :| [])
    pure (respond committed (AmendReportResponse . flip displayReportIn amended . bookReports))
    where
        amended = freshId 1 env
        decisions = traverse (resolved . resolveDecision (bookDecisions state))
