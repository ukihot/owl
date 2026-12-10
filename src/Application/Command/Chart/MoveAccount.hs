-- | 勘定科目の親の付替え（FR-ACC-003）。
module Application.Command.Chart.MoveAccount
    ( moveAccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Chart.MoveAccount
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Value (resolveAccount, resolveReason)
import Domain.Book (BookCommand (..), BookState, bookChart)
import Domain.Book.Account (AccountCommand (..))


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
