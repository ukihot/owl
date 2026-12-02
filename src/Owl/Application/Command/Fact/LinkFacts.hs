-- | 経済的事実の間の関係の記録（FR-EVT-005）。循環や重複はドメインが拒否する。
module Owl.Application.Command.Fact.LinkFacts
    ( linkFacts
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Fact.LinkFacts
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayFactLinkIn, resolveFact)
import Owl.Application.Port.Resolve.Value (resolveAmount)
import Owl.Domain.Book (BookCommand (..), BookState, bookFacts)
import Owl.Domain.Fact (FactCommand (..))
import Owl.Domain.Shared.Money (toMoney)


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
