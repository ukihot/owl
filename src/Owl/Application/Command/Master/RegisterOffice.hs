-- | 部署の登録（FR-MST-001）。最初の部署は帳簿の作成で登録するので、ここで登録する部署は主たる部署にならない。
module Owl.Application.Command.Master.RegisterOffice
    ( registerOffice
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Master.RegisterOffice
import Owl.Application.Port.Resolve.Input (toOfficeInput)
import Owl.Application.Port.Resolve.Reference (displayOfficeIn)
import Owl.Domain.Book (BookCommand (..), BookState, bookOffices)
import Owl.Domain.Office (OfficeCommand (..))


registerOffice
    :: CommandEnv
    -> BookState
    -> RegisterOfficeRequest
    -> Either AppError (Committed RegisterOfficeResponse)
registerOffice env state request = do
    let
        office = freshId 1 env
    committed <-
        commitCommands
            env
            state
            (WriteOffice (RegisterOffice office (toOfficeInput (roOffice request))) :| [])
    pure (respond committed (\s -> RegisterOfficeResponse (displayOfficeIn (bookOffices s) office)))
