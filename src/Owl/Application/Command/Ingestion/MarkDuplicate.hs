-- | 観測情報の重複の確認（FR-IMP-005）。利用者が確認した重複として、元の観測情報とともに残す。
module Owl.Application.Command.Ingestion.MarkDuplicate
    ( markDuplicate
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Ingestion.MarkDuplicate
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayObservationIn, resolveObservation)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookIngestion)
import Owl.Domain.Ingestion (IngestionCommand (..))


markDuplicate
    :: CommandEnv -> BookState -> MarkDuplicateRequest -> Either AppError (Committed MarkDuplicateResponse)
markDuplicate env state request = do
    (observation, original, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveObservation (bookIngestion state) (mdObservation request))
                <*> resolved (resolveObservation (bookIngestion state) (mdOriginal request))
                <*> resolved (resolveReason "reason" (mdReason request))
            )
    committed <-
        commitCommands env state (WriteIngestion (MarkDuplicate observation original reason) :| [])
    pure
        (respond committed (MarkDuplicateResponse . flip displayObservationIn observation . bookIngestion))
