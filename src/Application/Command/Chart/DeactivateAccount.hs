-- | 勘定科目の無効化（FR-ACC-004）。残高・未決済項目があれば拒否される（A6）。
module Application.Command.Chart.DeactivateAccount
    ( deactivateAccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Chart.DeactivateAccount
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Value (resolveAccount, resolveReason)
import Domain.Book (BookCommand (..), BookState, bookChart)
import Domain.Book.Account (AccountCommand (..))


deactivateAccount
    :: CommandEnv
    -> BookState
    -> DeactivateAccountRequest
    -> Either AppError (Committed DeactivateAccountResponse)
deactivateAccount env state request = do
    command <-
        requested
            ( DeactivateAccount
                <$> resolved (resolveAccount chart (daCode request))
                <*> resolved (resolveReason "reason" (daReason request))
            )
    committed <- commitCommands env state (WriteAccount command :| [])
    pure (respond committed (const (DeactivateAccountResponse (daCode request))))
    where
        chart = bookChart state
