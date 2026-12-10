-- | 証憑の関連付け（FR-EVD-004）。
module Application.Command.Evidence.LinkEvidence
    ( linkEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Evidence.LinkEvidence
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference
    ( displayEvidenceLinkIn
    , resolveEvidence
    , resolveSubject
    )
import Domain.Book (BookCommand (..), BookState, bookEvidence)

import Domain.Evidence qualified as Evidence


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
