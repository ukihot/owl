-- | 口座照合の確定（FR-REC-006）。確定した利用者と、確定時点の残高・差異・未対応の項目を答える（FR-REC-007）。
module Owl.Application.Command.Reconciliation.ConfirmReconciliation
    ( confirmReconciliation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Reconciliation.ConfirmReconciliation
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference
    ( displayLineIn
    , displayObservationIn
    , displayReconciliationIn
    , resolveReconciliation
    )
import Owl.Domain.Book (BookCommand (..), BookState, bookIngestion, bookLedger, bookReconciliation)
import Owl.Domain.Reconciliation
    ( RecResult (..)
    , ReconciliationCommand (..)
    , ReconciliationStatus (..)
    , findReconciliation
    , reconciliationStatus
    )
import Owl.Domain.Shared.Money (Currency (..), Money (..))


confirmReconciliation
    :: CommandEnv
    -> BookState
    -> ConfirmReconciliationRequest
    -> Either AppError (Committed ConfirmReconciliationResponse)
confirmReconciliation env state request = do
    reconciliation <-
        requested (resolved (resolveReconciliation (bookReconciliation state) (cfrReconciliation request)))
    committed <-
        commitCommands
            env
            state
            (WriteReconciliation (ConfirmReconciliation reconciliation (envActor env)) :| [])
    pure $
        respond committed $ \after ->
            let
                result = case reconciliationStatus <$> findReconciliation reconciliation (bookReconciliation after) of
                    Just (ReconciliationConfirmedStatus _ r) -> r
                    _ -> RecResult (Money JPY 0) Nothing Nothing [] [] Nothing []
            in
                ConfirmReconciliationResponse
                    { responseConfirmedReconciliation = displayReconciliationIn (bookReconciliation after) reconciliation
                    , responseLedgerBalance = ledgerBalance result
                    , responseStatementBalance = statementBalance result
                    , responseDifference = difference result
                    , responseUnexplained = unexplained result
                    , responseUnmatchedObservations =
                        map (displayObservationIn (bookIngestion after)) (unmatchedObservations result)
                    , responseUnmatchedLines = map (displayLineIn (bookLedger after)) (unmatchedLines result)
                    , responseCoverageGaps = coverageGaps result
                    }
