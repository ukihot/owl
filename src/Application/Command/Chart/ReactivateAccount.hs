-- | 勘定科目の再有効化。
module Application.Command.Chart.ReactivateAccount
    ( reactivateAccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Chart.ReactivateAccount
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Value (resolveAccount, resolveReason)
import Domain.Book (BookCommand (..), BookState, bookChart)
import Domain.Book.Account (AccountCommand (..))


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
