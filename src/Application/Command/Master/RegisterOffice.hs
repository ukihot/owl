-- | 拠点の登録（FR-MST-001）。最初の拠点は帳簿の作成で登録するので、ここで登録する拠点は主たる拠点にならない。
module Application.Command.Master.RegisterOffice
    ( registerOffice
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Master.RegisterOffice
import Application.Port.Resolve.Input (toOfficeInput)
import Application.Port.Resolve.Reference (displayOfficeIn)
import Domain.Book (BookCommand (..), BookState, bookOffices)
import Domain.Master.Office (OfficeCommand (..))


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
