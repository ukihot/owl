-- | 補助科目の再有効化（FR-MST-003）。
module Application.Command.Chart.ReactivateSubaccount
    ( reactivateSubaccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Chart.ReactivateSubaccount
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Value (resolveReason, resolveSubaccountCode)
import Domain.Book (BookCommand (..), BookState, bookChart)
import Domain.Book.Account (AccountCommand (..))


reactivateSubaccount
    :: CommandEnv
    -> BookState
    -> ReactivateSubaccountRequest
    -> Either AppError (Committed ReactivateSubaccountResponse)
reactivateSubaccount env state request = do
    ((account, subaccount), reason) <-
        requested
            ( (,)
                <$> resolved (resolveSubaccountCode (bookChart state) (rsAccount request) (rsCode request))
                <*> resolved (resolveReason "reason" (rsReason request))
            )
    committed <-
        commitCommands env state (WriteAccount (ReactivateSubaccount account subaccount reason) :| [])
    pure (respond committed (const (ReactivateSubaccountResponse (rsCode request))))
