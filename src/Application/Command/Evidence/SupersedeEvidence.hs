-- | 証憑の差替え（FR-EVD-005）。元の証憑は差替えの理由とともに残る。
module Application.Command.Evidence.SupersedeEvidence
    ( supersedeEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Evidence.SupersedeEvidence
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookEvidence)
import Domain.Evidence (EvidenceCommand (..))


supersedeEvidence
    :: CommandEnv
    -> BookState
    -> SupersedeEvidenceRequest
    -> Either AppError (Committed SupersedeEvidenceResponse)
supersedeEvidence env state request = do
    (old, new, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveEvidence (bookEvidence state) (seOld request))
                <*> resolved (resolveEvidence (bookEvidence state) (seNew request))
                <*> resolved (resolveReason "reason" (seReason request))
            )
    committed <- commitCommands env state (WriteEvidence (SupersedeEvidence old new reason) :| [])
    pure (respond committed (SupersedeEvidenceResponse . flip displayEvidenceIn old . bookEvidence))
