-- | 補助科目の再有効化（FR-MST-003）。
module Owl.Application.Command.Chart.ReactivateSubaccount
    ( reactivateSubaccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Chart.ReactivateSubaccount
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Value (resolveReason, resolveSubaccountCode)
import Owl.Domain.Book (BookCommand (..), BookState, bookChart)
import Owl.Domain.Book.Account (AccountCommand (..))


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
