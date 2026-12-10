{- | 明細と仕訳明細の対応付け（FR-REC-003, FR-REC-004）。理由を付ければ手作業の対応付けとし、
省略すれば事実と判断を辿った一意の候補だけを対応付ける。
-}
module Application.Command.Reconciliation.PairItems
    ( pairItems
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Reconciliation.PairItems
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference
    ( displayReconciliationIn
    , resolveLine
    , resolveObservation
    , resolveReconciliation
    )
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookIngestion, bookLedger, bookReconciliation)
import Domain.Reconciliation (PairChoice (..), ReconciliationCommand (..))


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
