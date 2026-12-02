-- | 証憑の差替え（FR-EVD-005）。元の証憑は差替えの理由とともに残る。
module Owl.Application.Command.Evidence.SupersedeEvidence
    ( supersedeEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Evidence.SupersedeEvidence
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayEvidenceIn, resolveEvidence)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookEvidence)
import Owl.Domain.Evidence (EvidenceCommand (..))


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
