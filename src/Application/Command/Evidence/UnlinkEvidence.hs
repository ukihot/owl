-- | 証憑の関連付けの解除（FR-EVD-004）。関連付けは解除の理由とともに残る。
module Application.Command.Evidence.UnlinkEvidence
    ( unlinkEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Evidence.UnlinkEvidence
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEvidenceLinkIn, resolveEvidenceLink)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookEvidence)
import Domain.Evidence (EvidenceCommand (..))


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
