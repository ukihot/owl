-- | 下書きの経済的事実の破棄（FR-EVT-002）。
module Owl.Application.Command.Fact.DiscardDraftFact
    ( discardDraftFact
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Fact.DiscardDraftFact
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayFactIn, resolveFact)
import Owl.Domain.Book (BookCommand (..), BookState, bookFacts)
import Owl.Domain.Fact (FactCommand (..))


discardDraftFact
    :: CommandEnv
    -> BookState
    -> DiscardDraftFactRequest
    -> Either AppError (Committed DiscardDraftFactResponse)
discardDraftFact env state request = do
    fact <- requested (resolved (resolveFact facts (ddFact request)))
    committed <- commitCommands env state (WriteFact (DiscardDraftFact fact) :| [])
    -- 破棄した事実は以後の一覧に現れないので、破棄前の帳簿での表示形式で応答する
    pure (respond committed (const (DiscardDraftFactResponse (displayFactIn facts fact))))
    where
        facts = bookFacts state
