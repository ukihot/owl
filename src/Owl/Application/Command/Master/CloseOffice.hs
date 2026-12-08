-- | 事業所の閉鎖（FR-MST-001）。主たる事業所を閉鎖するときは、後継の指定と同じ Tx で切り替える（MS1, MS2）。
module Owl.Application.Command.Master.CloseOffice
    ( closeOffice
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Master.CloseOffice
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayOfficeIn, resolveOffice)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookOffices)
import Owl.Domain.Office (OfficeCommand (..))


closeOffice
    :: CommandEnv -> BookState -> CloseOfficeRequest -> Either AppError (Committed CloseOfficeResponse)
closeOffice env state request = do
    (office, successor, reason) <-
        requested
            ( (,,)
                <$> resolved (resolve (clOffice request))
                <*> traverse (resolved . resolve) (clSuccessor request)
                <*> resolved (resolveReason "reason" (clReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteOffice (CloseOffice office (clClosedOn request) successor reason) :| [])
    pure (respond committed (\s -> CloseOfficeResponse (displayOfficeIn (bookOffices s) office)))
    where
        resolve = resolveOffice (bookOffices state)
