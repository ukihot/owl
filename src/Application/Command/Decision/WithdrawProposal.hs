-- | 提案中の会計判断の取下げ。提案は取下げの理由とともに残る。
module Application.Command.Decision.WithdrawProposal
    ( withdrawProposal
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Decision.WithdrawProposal
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayDecisionIn, resolveDecision)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookDecisions)
import Domain.Decision (DecisionCommand (..))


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
