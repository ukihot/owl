-- | 観測情報の判定の取消（FR-IMP-012）。判定の履歴は残る。
module Application.Command.Ingestion.UnresolveObservation
    ( unresolveObservation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Ingestion.UnresolveObservation
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayObservationIn, resolveObservation)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookIngestion)
import Domain.Ingestion (IngestionCommand (..))


unresolveObservation
    :: CommandEnv
    -> BookState
    -> UnresolveObservationRequest
    -> Either AppError (Committed UnresolveObservationResponse)
unresolveObservation env state request = do
    (observation, reason) <-
        requested
            ( (,)
                <$> resolved (resolveObservation (bookIngestion state) (uoObservation request))
                <*> resolved (resolveReason "reason" (uoReason request))
            )
    committed <-
        commitCommands env state (WriteIngestion (UnresolveObservation observation reason) :| [])
    pure
        ( respond
            committed
            (UnresolveObservationResponse . flip displayObservationIn observation . bookIngestion)
        )
