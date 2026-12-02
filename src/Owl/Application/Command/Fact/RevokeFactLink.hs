-- | 経済的事実の間の関係の取消（FR-TRC-007）。関係は取消の理由とともに残る。
module Owl.Application.Command.Fact.RevokeFactLink
    ( revokeFactLink
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Fact.RevokeFactLink
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayFactLinkIn, resolveFactLink)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookFacts)
import Owl.Domain.Fact (FactCommand (..))


revokeFactLink
    :: CommandEnv
    -> BookState
    -> RevokeFactLinkRequest
    -> Either AppError (Committed RevokeFactLinkResponse)
revokeFactLink env state request = do
    (link, reason) <-
        requested
            ( (,)
                <$> resolved (resolveFactLink (bookFacts state) (rflLink request))
                <*> resolved (resolveReason "reason" (rflReason request))
            )
    committed <- commitCommands env state (WriteFact (RevokeFactLink link reason) :| [])
    pure (respond committed (RevokeFactLinkResponse . flip displayFactLinkIn link . bookFacts))
