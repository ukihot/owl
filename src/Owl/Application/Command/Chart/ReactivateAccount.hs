-- | 勘定科目の再有効化。
module Owl.Application.Command.Chart.ReactivateAccount
    ( reactivateAccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Chart.ReactivateAccount
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Value (resolveAccount, resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookChart)
import Owl.Domain.Book.Account (AccountCommand (..))


reactivateAccount
    :: CommandEnv
    -> BookState
    -> ReactivateAccountRequest
    -> Either AppError (Committed ReactivateAccountResponse)
reactivateAccount env state request = do
    command <-
        requested
            ( ReactivateAccount
                <$> resolved (resolveAccount chart (rcaCode request))
                <*> resolved (resolveReason "reason" (rcaReason request))
            )
    committed <- commitCommands env state (WriteAccount command :| [])
    pure (respond committed (const (ReactivateAccountResponse (rcaCode request))))
    where
        chart = bookChart state
