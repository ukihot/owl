-- | 証憑の関連付けの解除（FR-EVD-004）。関連付けは解除の理由とともに残る。
module Owl.Application.Command.Evidence.UnlinkEvidence
    ( unlinkEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Evidence.UnlinkEvidence
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayEvidenceLinkIn, resolveEvidenceLink)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookEvidence)
import Owl.Domain.Evidence (EvidenceCommand (..))


unlinkEvidence
    :: CommandEnv
    -> BookState
    -> UnlinkEvidenceRequest
    -> Either AppError (Committed UnlinkEvidenceResponse)
unlinkEvidence env state request = do
    (link, reason) <-
        requested
            ( (,)
                <$> resolved (resolveEvidenceLink (bookEvidence state) (ulLink request))
                <*> resolved (resolveReason "reason" (ulReason request))
            )
    committed <- commitCommands env state (WriteEvidence (UnlinkEvidence link reason) :| [])
    pure (respond committed (UnlinkEvidenceResponse . flip displayEvidenceLinkIn link . bookEvidence))
