-- | 主たる拠点の切替（FR-MST-001）。旧拠点の解除と新拠点の指定を一つの Tx で記録する（MS1）。
module Application.Command.Master.SetPrimaryOffice
    ( setPrimaryOffice
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Master.SetPrimaryOffice
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayOfficeIn, resolveOffice)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookOffices)
import Domain.Master.Office (OfficeCommand (..))


setPrimaryOffice
    :: CommandEnv
    -> BookState
    -> SetPrimaryOfficeRequest
    -> Either AppError (Committed SetPrimaryOfficeResponse)
setPrimaryOffice env state request = do
    (office, reason) <-
        requested
            ( (,)
                <$> resolved (resolveOffice (bookOffices state) (spOffice request))
                <*> resolved (resolveReason "reason" (spReason request))
            )
    committed <- commitCommands env state (WriteOffice (SetPrimaryOffice office reason) :| [])
    pure (respond committed (\s -> SetPrimaryOfficeResponse (displayOfficeIn (bookOffices s) office)))
