-- | 契約の解約（FR-CTR-002）。解約した契約は削除せず、過去の記録からの参照は解決できる。
module Application.Command.Contract.TerminateContract
    ( terminateContract
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.TerminateContract
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookContracts)
import Domain.Contract (ContractCommand (..))


terminateContract
    :: CommandEnv
    -> BookState
    -> TerminateContractRequest
    -> Either AppError (Committed TerminateContractResponse)
terminateContract env state request = do
    (contract, reason) <-
        requested
            ( (,)
                <$> resolved (resolveContract (bookContracts state) (tcContract request))
                <*> resolved (resolveReason "reason" (tcReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteContract (TerminateContract contract (tcTerminatedOn request) reason) :| [])
    pure
        ( respond
            committed
            (\s -> TerminateContractResponse (displayContractIn (bookContracts s) contract))
        )
