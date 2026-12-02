-- | 観測情報の照合候補の却下（FR-IMP-010）。却下した候補は再び提示しない。
module Owl.Application.Command.Ingestion.RejectCandidate
    ( rejectCandidate
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Ingestion.RejectCandidate
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference
    ( displayObservationIn
    , resolveFact
    , resolveObservation
    )
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookFacts, bookIngestion)
import Owl.Domain.Ingestion (IngestionCommand (..))


rejectCandidate
    :: CommandEnv
    -> BookState
    -> RejectCandidateRequest
    -> Either AppError (Committed RejectCandidateResponse)
rejectCandidate env state request = do
    (observation, fact, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveObservation (bookIngestion state) (rjObservation request))
                <*> resolved (resolveFact (bookFacts state) (rjFact request))
                <*> resolved (resolveReason "reason" (rjReason request))
            )
    committed <-
        commitCommands env state (WriteIngestion (RejectCandidate observation fact reason) :| [])
    pure
        (respond committed (RejectCandidateResponse . flip displayObservationIn observation . bookIngestion))
