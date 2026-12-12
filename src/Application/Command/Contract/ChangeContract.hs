-- | 契約の変更（FR-CTR-002）。識別子は変わらず、変更前の値はイベントの履歴に残る。
module Application.Command.Contract.ChangeContract
    ( changeContract
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.ChangeContract
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookContracts)
import Domain.Contract (ContractCommand (..))


changeContract
    :: CommandEnv
    -> BookState
    -> ChangeContractRequest
    -> Either AppError (Committed ChangeContractResponse)
changeContract env state request = do
    (contract, reason) <-
        requested
            ( (,)
                <$> resolved (resolveContract (bookContracts state) (ccContract request))
                <*> resolved (resolveReason "reason" (ccReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteContract (ChangeContract contract (ccContent request) reason) :| [])
    pure
        (respond committed (\s -> ChangeContractResponse (displayContractIn (bookContracts s) contract)))
