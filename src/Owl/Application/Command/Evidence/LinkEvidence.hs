-- | 証憑の関連付け（FR-EVD-004）。
module Owl.Application.Command.Evidence.LinkEvidence
    ( linkEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Evidence.LinkEvidence
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference
    ( displayEvidenceLinkIn
    , resolveEvidence
    , resolveSubject
    )
import Owl.Domain.Book (BookCommand (..), BookState, bookEvidence)

import Owl.Domain.Evidence qualified as Evidence


linkEvidence
    :: CommandEnv -> BookState -> LinkEvidenceRequest -> Either AppError (Committed LinkEvidenceResponse)
linkEvidence env state request = do
    (subject, evidence) <-
        requested
            ( (,)
                <$> resolved (resolveSubject state (leSubject request))
                <*> resolved (resolveEvidence (bookEvidence state) (leEvidence request))
            )
    let
        link = freshId 1 env
        command =
            maybe
                Evidence.LinkEvidence
                (\note l s e -> Evidence.LinkEvidenceWithNote l s e note)
                (leNote request)
    committed <- commitCommands env state (WriteEvidence (command link subject evidence) :| [])
    pure (respond committed (LinkEvidenceResponse . flip displayEvidenceLinkIn link . bookEvidence))
