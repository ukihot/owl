-- | 証憑の取下げ（FR-EVD-006）。証憑は取下げの理由とともに残る。
module Application.Command.Evidence.WithdrawEvidence
    ( withdrawEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Evidence.WithdrawEvidence
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookEvidence)
import Domain.Evidence (EvidenceCommand (..))


withdrawEvidence
    :: CommandEnv
    -> BookState
    -> WithdrawEvidenceRequest
    -> Either AppError (Committed WithdrawEvidenceResponse)
withdrawEvidence env state request = do
    (evidence, reason) <-
        requested
            ( (,)
                <$> resolved (resolveEvidence (bookEvidence state) (wdEvidence request))
                <*> resolved (resolveReason "reason" (wdReason request))
            )
    committed <- commitCommands env state (WriteEvidence (WithdrawEvidence evidence reason) :| [])
    pure (respond committed (WithdrawEvidenceResponse . flip displayEvidenceIn evidence . bookEvidence))
