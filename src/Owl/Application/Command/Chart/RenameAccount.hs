-- | 勘定科目の名称・コードの変更（FR-ACC-003）。識別子は変わらない（A4）。
module Owl.Application.Command.Chart.RenameAccount
    ( renameAccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Chart.RenameAccount
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Value (resolveAccount, resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookChart)
import Owl.Domain.Book.Account (AccountCommand (..))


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
