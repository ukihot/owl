-- | 観測情報と経済的事実の同一性の確認（FR-IMP-009）。誰が・どの事実と・なぜ同一と判断したかを残す。
module Owl.Application.Command.Ingestion.IdentifyObservation
    ( identifyObservation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Ingestion.IdentifyObservation
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference
    ( displayObservationIn
    , resolveFact
    , resolveObservation
    )
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookFacts, bookIngestion)
import Owl.Domain.Ingestion (IngestionCommand (..))


identifyObservation
    :: CommandEnv
    -> BookState
    -> IdentifyObservationRequest
    -> Either AppError (Committed IdentifyObservationResponse)
identifyObservation env state request = do
    (observation, fact, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveObservation (bookIngestion state) (ioObservation request))
                <*> resolved (resolveFact (bookFacts state) (ioFact request))
                <*> resolved (resolveReason "reason" (ioReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteIngestion (IdentifyObservation observation fact (envActor env) reason) :| [])
    pure
        ( respond
            committed
            (IdentifyObservationResponse . flip displayObservationIn observation . bookIngestion)
        )
