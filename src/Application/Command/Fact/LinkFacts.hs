-- | 経済的事実の間の関係の記録（FR-EVT-005）。循環や重複はドメインが拒否する。
module Application.Command.Fact.LinkFacts
    ( linkFacts
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Fact.LinkFacts
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayFactLinkIn, resolveFact)
import Application.Port.Resolve.Value (resolveAmount)
import Domain.Book (BookCommand (..), BookState, bookFacts)
import Domain.Fact (FactCommand (..))
import Domain.Shared.Money (toMoney)


linkFacts
    :: CommandEnv -> BookState -> LinkFactsRequest -> Either AppError (Committed LinkFactsResponse)
linkFacts env state request = do
    (from, to, value) <-
        requested
            ( (,,)
                <$> resolved (resolveFact (bookFacts state) (lfFrom request))
                <*> resolved (resolveFact (bookFacts state) (lfTo request))
                <*> traverse (resolved . resolveAmount) (lfAmount request)
            )
    committed <-
        commitCommands
            env
            state
            (WriteFact (LinkFacts link from to (lfKind request) (toMoney <$> value)) :| [])
    pure (respond committed (LinkFactsResponse . flip displayFactLinkIn link . bookFacts))
    where
        link = freshId 1 env
