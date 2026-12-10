-- | 勘定科目の名称・コードの変更（FR-ACC-003）。識別子は変わらない（A4）。
module Application.Command.Chart.RenameAccount
    ( renameAccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Chart.RenameAccount
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Value (resolveAccount, resolveReason)
import Domain.Book (BookCommand (..), BookState, bookChart)
import Domain.Book.Account (AccountCommand (..))


renameAccount
    :: CommandEnv -> BookState -> RenameAccountRequest -> Either AppError (Committed RenameAccountResponse)
renameAccount env state request = do
    command <-
        requested
            ( RenameAccount
                <$> resolved (resolveAccount chart (raCode request))
                <*> pure (raNewCode request)
                <*> pure (raNewName request)
                <*> resolved (resolveReason "reason" (raReason request))
            )
    committed <- commitCommands env state (WriteAccount command :| [])
    pure (respond committed (const (RenameAccountResponse (raNewCode request))))
    where
        chart = bookChart state
