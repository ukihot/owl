-- | 事業所の名称・所在地・開設日の変更（FR-MST-001）。識別子は変わらず、変更前の値はイベントの履歴に残る（MS3）。
module Owl.Application.Command.Master.ChangeOffice
    ( changeOffice
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Master.ChangeOffice
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (toOfficeInput)
import Owl.Application.Port.Resolve.Reference (displayOfficeIn, resolveOffice)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookOffices)
import Owl.Domain.Office (OfficeCommand (..))


changeOffice
    :: CommandEnv -> BookState -> ChangeOfficeRequest -> Either AppError (Committed ChangeOfficeResponse)
changeOffice env state request = do
    (office, reason) <-
        requested
            ( (,)
                <$> resolved (resolveOffice (bookOffices state) (coOffice request))
                <*> resolved (resolveReason "reason" (coReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteOffice (ChangeOffice office (toOfficeInput (coContent request)) reason) :| [])
    pure (respond committed (\s -> ChangeOfficeResponse (displayOfficeIn (bookOffices s) office)))
