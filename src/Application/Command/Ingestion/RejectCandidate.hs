-- | 観測情報の照合候補の却下（FR-IMP-010）。却下した候補は再び提示しない。
module Application.Command.Ingestion.RejectCandidate
    ( rejectCandidate
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Ingestion.RejectCandidate
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference
    ( displayObservationIn
    , resolveFact
    , resolveObservation
    )
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookFacts, bookIngestion)
import Domain.Ingestion (IngestionCommand (..))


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
