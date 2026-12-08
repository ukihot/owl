-- | 補助科目の追加（FR-MST-003）。補助科目は親の勘定科目の集約を経由して作る（A8）。
module Owl.Application.Command.Chart.AddSubaccount
    ( addSubaccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Chart.AddSubaccount
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Value (resolveAccount)
import Owl.Domain.Book (BookCommand (..), BookState, bookChart)
import Owl.Domain.Book.Account (AccountCommand (..))


addSubaccount
    :: CommandEnv -> BookState -> AddSubaccountRequest -> Either AppError (Committed AddSubaccountResponse)
addSubaccount env state request = do
    account <- requested (resolved (resolveAccount (bookChart state) (asAccount request)))
    committed <-
        commitCommands
            env
            state
            (WriteAccount (AddSubaccount account (freshId 1 env) (asCode request) (asName request)) :| [])
    pure (respond committed (const (AddSubaccountResponse (asCode request))))
