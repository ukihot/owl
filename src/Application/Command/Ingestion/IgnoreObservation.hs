-- | 観測情報の対象外の指定（FR-IMP-011）。
module Application.Command.Ingestion.IgnoreObservation
    ( ignoreObservation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Ingestion.IgnoreObservation
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayObservationIn, resolveObservation)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookIngestion)
import Domain.Ingestion (IngestionCommand (..))


ignoreObservation
    :: CommandEnv
    -> BookState
    -> IgnoreObservationRequest
    -> Either AppError (Committed IgnoreObservationResponse)
ignoreObservation env state request = do
    (observation, reason) <-
        requested
            ( (,)
                <$> resolved (resolveObservation (bookIngestion state) (igObservation request))
                <*> resolved (resolveReason "reason" (igReason request))
            )
    committed <- commitCommands env state (WriteIngestion (IgnoreObservation observation reason) :| [])
    pure
        ( respond
            committed
            (IgnoreObservationResponse . flip displayObservationIn observation . bookIngestion)
        )
