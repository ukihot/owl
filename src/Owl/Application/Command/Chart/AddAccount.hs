-- | 勘定科目の追加（FR-ACC-001）。科目の種類は親から引き継ぐ。
module Owl.Application.Command.Chart.AddAccount
    ( addAccount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Chart.AddAccount
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Value (resolveAccount)
import Owl.Domain.Book (BookCommand (..), BookState, bookChart)
import Owl.Domain.Book.Account (AccountCommand (..), NewAccount (..))


addAccount
    :: CommandEnv -> BookState -> AddAccountRequest -> Either AppError (Committed AddAccountResponse)
addAccount env state request = do
    parentId <- requested (resolved (resolveAccount (bookChart state) (aaParent request)))
    let
        account =
            NewAccount
                { naCode = aaCode request
                , naName = aaName request
                , naParent = Just parentId
                , naAccountType = Nothing
                , naPostable = aaPostable request
                , naContra = aaContra request
                , naOpenItem = aaOpenItem request
                , naReconcilable = aaReconcilable request
                }
    committed <- commitCommands env state (WriteAccount (AddAccount (freshId 1 env) account) :| [])
    pure (respond committed (const (AddAccountResponse (aaCode request))))
