-- | 契約台帳のユースケース（FR-CTR-*）。
module Application.Command.Contract
    ( registerContract
    , changeContract
    , terminateContract
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract
import Domain.Book (BookCommand (..), BookState)
import Domain.Contract (ContractCommand (..))
import Domain.Shared.Id (displayId)


registerContract
    :: CommandEnv
    -> BookState
    -> RegisterContractRequest
    -> Either AppError (Committed RegisterContractResponse)
registerContract env state request = do
    let
        contract = freshId 1 env
    committed <-
        commitCommands env state (WriteContract (RegisterContract contract (rcContractContent request)) :| [])
    pure
        ( respond
            committed
            (\_ -> RegisterContractResponse (displayId contract))
        )


changeContract
    :: CommandEnv
    -> BookState
    -> ChangeContractRequest
    -> Either AppError (Committed ())
changeContract env state request =
    commitCommands
        env
        state
        (WriteContract (ChangeContract (ccContract request) (ccContent request) (ccReason request)) :| [])


terminateContract
    :: CommandEnv
    -> BookState
    -> TerminateContractRequest
    -> Either AppError (Committed ())
terminateContract env state request =
    commitCommands
        env
        state
        (WriteContract (TerminateContract (tcContract request) (tcTerminatedOn request) (tcReason request)) :| [])
