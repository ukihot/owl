-- | 勘定科目の親の付替え（FR-ACC-003）。
module Owl.Application.Command.Chart.MoveAccount
    ( moveAccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Chart.MoveAccount
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Value (resolveAccount, resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookChart)
import Owl.Domain.Book.Account (AccountCommand (..))


moveAccount
    :: CommandEnv -> BookState -> MoveAccountRequest -> Either AppError (Committed MoveAccountResponse)
moveAccount env state request = do
    command <-
        requested
            ( MoveAccount
                <$> resolved (resolveAccount chart (maCode request))
                <*> resolved (resolveAccount chart (maNewParent request))
                <*> resolved (resolveReason "reason" (maReason request))
            )
    committed <- commitCommands env state (WriteAccount command :| [])
    pure (respond committed (const (MoveAccountResponse (maCode request))))
    where
        chart = bookChart state
