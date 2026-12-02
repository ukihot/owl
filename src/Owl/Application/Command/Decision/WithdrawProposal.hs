-- | 提案中の会計判断の取下げ。提案は取下げの理由とともに残る。
module Owl.Application.Command.Decision.WithdrawProposal
    ( withdrawProposal
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Decision.WithdrawProposal
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayDecisionIn, resolveDecision)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookDecisions)
import Owl.Domain.Decision (DecisionCommand (..))


withdrawProposal
    :: CommandEnv
    -> BookState
    -> WithdrawProposalRequest
    -> Either AppError (Committed WithdrawProposalResponse)
withdrawProposal env state request = do
    (decision, reason) <-
        requested
            ( (,)
                <$> resolved (resolveDecision (bookDecisions state) (wpDecision request))
                <*> resolved (resolveReason "reason" (wpReason request))
            )
    committed <- commitCommands env state (WriteDecision (WithdrawProposal decision reason) :| [])
    pure
        (respond committed (WithdrawProposalResponse . flip displayDecisionIn decision . bookDecisions))
