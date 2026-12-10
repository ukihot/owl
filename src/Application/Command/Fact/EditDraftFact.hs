-- | 下書きの経済的事実の編集（FR-EVT-002）。確定済みの事実は改訂で直す。
module Application.Command.Fact.EditDraftFact
    ( editDraftFact
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Fact.EditDraftFact
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveFactContent)
import Application.Port.Resolve.Reference (displayFactIn, resolveFact)
import Domain.Book (BookCommand (..), BookState, bookFacts)
import Domain.Fact (FactCommand (..))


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
