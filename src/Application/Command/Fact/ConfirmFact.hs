-- | 下書きの経済的事実の確定（FR-EVT-002）。
module Application.Command.Fact.ConfirmFact
    ( confirmFact
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Fact.ConfirmFact
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayFactIn, resolveFact)
import Domain.Book (BookCommand (..), BookState, bookFacts)
import Domain.Fact (FactCommand (..))


confirmFact
    :: CommandEnv -> BookState -> ConfirmFactRequest -> Either AppError (Committed ConfirmFactResponse)
confirmFact env state request = do
    fact <- requested (resolved (resolveFact (bookFacts state) (cfFact request)))
    committed <- commitCommands env state (WriteFact (ConfirmFact fact) :| [])
    pure (respond committed (ConfirmFactResponse . flip displayFactIn fact . bookFacts))
