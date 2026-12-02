-- | 証憑の取下げ（FR-EVD-006）。証憑は取下げの理由とともに残る。
module Owl.Application.Command.Evidence.WithdrawEvidence
    ( withdrawEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Evidence.WithdrawEvidence
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookEvidence)
import Owl.Domain.Evidence (EvidenceCommand (..))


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
