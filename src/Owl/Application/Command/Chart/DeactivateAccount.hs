-- | 勘定科目の無効化（FR-ACC-004）。残高・未決済項目があれば拒否される（A6）。
module Owl.Application.Command.Chart.DeactivateAccount
    ( deactivateAccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Chart.DeactivateAccount
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Value (resolveAccount, resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookChart)
import Owl.Domain.Book.Account (AccountCommand (..))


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
