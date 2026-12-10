-- | 経済的事実の間の関係の取消（FR-TRC-007）。関係は取消の理由とともに残る。
module Application.Command.Fact.RevokeFactLink
    ( revokeFactLink
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Fact.RevokeFactLink
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayFactLinkIn, resolveFactLink)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookFacts)
import Domain.Fact (FactCommand (..))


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
