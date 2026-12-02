-- | 下書きの経済的事実の確定（FR-EVT-002）。
module Owl.Application.Command.Fact.ConfirmFact
    ( confirmFact
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Fact.ConfirmFact
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayFactIn, resolveFact)
import Owl.Domain.Book (BookCommand (..), BookState, bookFacts)
import Owl.Domain.Fact (FactCommand (..))


confirmFact
    :: CommandEnv -> BookState -> ConfirmFactRequest -> Either AppError (Committed ConfirmFactResponse)
confirmFact env state request = do
    fact <- requested (resolved (resolveFact (bookFacts state) (cfFact request)))
    committed <- commitCommands env state (WriteFact (ConfirmFact fact) :| [])
    pure (respond committed (ConfirmFactResponse . flip displayFactIn fact . bookFacts))
