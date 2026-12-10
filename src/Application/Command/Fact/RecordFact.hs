-- | 経済的事実の手入力による記録（FR-EVT-001）。手入力の理由は由来として残る（FR-EVT-003）。
module Application.Command.Fact.RecordFact
    ( recordFact
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Fact.RecordFact
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveFactContent)
import Application.Port.Resolve.Reference (displayFactIn)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookFacts)
import Domain.Fact (FactCommand (..), FactOrigin (..))


recordFact
    :: CommandEnv -> BookState -> RecordFactRequest -> Either AppError (Committed RecordFactResponse)
recordFact env state request = do
    (content, reason) <-
        requested
            ( (,)
                <$> resolveFactContent state (rfContent request)
                <*> resolved (resolveReason "reason" (rfReason request))
            )
    committed <-
        commitCommands
            env
            state
            ( WriteFact
                (RecordFact (factKnowledge env (rfKnownOn request)) fact (rfStatus request) (Manual reason) content)
                :| []
            )
    pure (respond committed (RecordFactResponse . flip displayFactIn fact . bookFacts))
    where
        fact = freshId 1 env
