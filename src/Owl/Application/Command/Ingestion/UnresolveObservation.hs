-- | 観測情報の判定の取消（FR-IMP-012）。判定の履歴は残る。
module Owl.Application.Command.Ingestion.UnresolveObservation
    ( unresolveObservation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Ingestion.UnresolveObservation
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayObservationIn, resolveObservation)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookIngestion)
import Owl.Domain.Ingestion (IngestionCommand (..))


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
