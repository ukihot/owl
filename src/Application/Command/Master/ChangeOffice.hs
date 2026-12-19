-- | 拠点の名称・所在地・開設日の変更（FR-MST-001）。識別子は変わらず、変更前の値はイベントの履歴に残る（MS3）。
module Application.Command.Master.ChangeOffice
    ( changeOffice
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Master.ChangeOffice
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (toOfficeInput)
import Application.Port.Resolve.Reference (displayOfficeIn, resolveOffice)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookOffices)
import Domain.Master.Office (OfficeCommand (..))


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
