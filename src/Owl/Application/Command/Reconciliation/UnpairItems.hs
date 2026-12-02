-- | 明細と仕訳明細の対応付けの解除（FR-REC-004）。
module Owl.Application.Command.Reconciliation.UnpairItems
    ( unpairItems
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Reconciliation.UnpairItems
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference
    ( displayReconciliationIn
    , resolveObservation
    , resolveReconciliation
    )
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookIngestion, bookReconciliation)
import Owl.Domain.Reconciliation (ReconciliationCommand (..))


unpairItems
    :: CommandEnv -> BookState -> UnpairItemsRequest -> Either AppError (Committed UnpairItemsResponse)
unpairItems env state request = do
    (reconciliation, observation, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveReconciliation (bookReconciliation state) (unpReconciliation request))
                <*> resolved (resolveObservation (bookIngestion state) (unpObservation request))
                <*> resolved (resolveReason "reason" (unpReason request))
            )
    committed <-
        commitCommands env state (WriteReconciliation (UnpairItems reconciliation observation reason) :| [])
    pure
        ( respond
            committed
            (UnpairItemsResponse . flip displayReconciliationIn reconciliation . bookReconciliation)
        )
