-- | 観測情報の対象外の指定（FR-IMP-011）。
module Owl.Application.Command.Ingestion.IgnoreObservation
    ( ignoreObservation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Ingestion.IgnoreObservation
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayObservationIn, resolveObservation)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookIngestion)
import Owl.Domain.Ingestion (IngestionCommand (..))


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
