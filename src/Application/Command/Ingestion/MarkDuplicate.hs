-- | 観測情報の重複の確認（FR-IMP-005）。利用者が確認した重複として、元の観測情報とともに残す。
module Application.Command.Ingestion.MarkDuplicate
    ( markDuplicate
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Ingestion.MarkDuplicate
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayObservationIn, resolveObservation)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookIngestion)
import Domain.Ingestion (IngestionCommand (..))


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
