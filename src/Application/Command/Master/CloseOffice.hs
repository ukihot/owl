-- | 拠点の閉鎖（FR-MST-001）。主たる拠点を閉鎖するときは、後継の指定と同じ Tx で切り替える（MS1, MS2）。
module Application.Command.Master.CloseOffice
    ( closeOffice
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Master.CloseOffice
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayOfficeIn, resolveOffice)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookOffices)
import Domain.Master.Office (OfficeCommand (..))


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
