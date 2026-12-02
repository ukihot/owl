{- | 明細と仕訳明細の対応付け（FR-REC-003, FR-REC-004）。理由を付ければ手作業の対応付けとし、
省略すれば事実と判断を辿った一意の候補だけを対応付ける。
-}
module Owl.Application.Command.Reconciliation.PairItems
    ( pairItems
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Reconciliation.PairItems
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference
    ( displayReconciliationIn
    , resolveLine
    , resolveObservation
    , resolveReconciliation
    )
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookIngestion, bookLedger, bookReconciliation)
import Owl.Domain.Reconciliation (PairChoice (..), ReconciliationCommand (..))


pairItems
    :: CommandEnv -> BookState -> PairItemsRequest -> Either AppError (Committed PairItemsResponse)
pairItems env state request = do
    (reconciliation, observation, line, choice) <-
        requested
            ( (,,,)
                <$> resolved (resolveReconciliation (bookReconciliation state) (pairReconciliation request))
                <*> resolved (resolveObservation (bookIngestion state) (pairObservation request))
                <*> resolved (resolveLine (bookLedger state) (pairLine request))
                <*> maybe
                    (pure UseTrace)
                    (fmap ManualPair . resolved . resolveReason "reason")
                    (pairManualReason request)
            )
    committed <-
        commitCommands
            env
            state
            (WriteReconciliation (PairItems reconciliation observation line choice) :| [])
    pure
        ( respond
            committed
            (PairItemsResponse . flip displayReconciliationIn reconciliation . bookReconciliation)
        )
