-- | 下書きの経済的事実の編集（FR-EVT-002）。確定済みの事実は改訂で直す。
module Owl.Application.Command.Fact.EditDraftFact
    ( editDraftFact
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Fact.EditDraftFact
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (resolveFactContent)
import Owl.Application.Port.Resolve.Reference (displayFactIn, resolveFact)
import Owl.Domain.Book (BookCommand (..), BookState, bookFacts)
import Owl.Domain.Fact (FactCommand (..))


editDraftFact
    :: CommandEnv -> BookState -> EditDraftFactRequest -> Either AppError (Committed EditDraftFactResponse)
editDraftFact env state request = do
    (fact, content) <-
        requested
            ( (,)
                <$> resolved (resolveFact (bookFacts state) (edFact request))
                <*> resolveFactContent state (edContent request)
            )
    committed <- commitCommands env state (WriteFact (EditDraftFact fact content) :| [])
    pure (respond committed (EditDraftFactResponse . flip displayFactIn fact . bookFacts))
