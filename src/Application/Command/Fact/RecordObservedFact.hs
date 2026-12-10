{- | 観測情報に基づく経済的事実の記録（FR-EVT-001）。事実の由来に観測情報を残し、
同じ Tx で各観測情報をこの事実と同一と確認する（FR-IMP-009）。どれかが確認できなければ何も記録しない。
-}
module Application.Command.Fact.RecordObservedFact
    ( recordObservedFact
    )
where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Fact.RecordObservedFact
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveFactContent)
import Application.Port.Resolve.Reference (displayFactIn, resolveObservation)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookFacts, bookIngestion)
import Domain.Fact (FactCommand (..), FactOrigin (..), InitialFactStatus (..))
import Domain.Ingestion (IngestionCommand (..))


recordObservedFact
    :: CommandEnv
    -> BookState
    -> RecordObservedFactRequest
    -> Either AppError (Committed RecordObservedFactResponse)
recordObservedFact env state request = do
    (observations, content, reason) <-
        requested
            ( (,,)
                <$> traverse (resolved . resolveObservation (bookIngestion state)) (roObservations request)
                <*> resolveFactContent state (roContent request)
                <*> resolved (resolveReason "reason" (roReason request))
            )
    committed <-
        commitCommands env state $
            WriteFact
                (RecordFact (factKnowledge env (roKnownOn request)) fact AsConfirmed (Observed observations) content)
                :| [WriteIngestion (IdentifyObservation o fact (envActor env) reason) | o <- toList observations]
    pure (respond committed (RecordObservedFactResponse . flip displayFactIn fact . bookFacts))
    where
        fact = freshId 1 env
