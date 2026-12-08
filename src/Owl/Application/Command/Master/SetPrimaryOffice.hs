-- | 主たる事業所の切替（FR-MST-001）。旧事業所の解除と新事業所の指定を一つの Tx で記録する（MS1）。
module Owl.Application.Command.Master.SetPrimaryOffice
    ( setPrimaryOffice
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Master.SetPrimaryOffice
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayOfficeIn, resolveOffice)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookOffices)
import Owl.Domain.Office (OfficeCommand (..))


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
