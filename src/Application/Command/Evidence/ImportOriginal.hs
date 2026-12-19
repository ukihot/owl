module Application.Command.Evidence.ImportOriginal (acquireOriginal) where

import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)

import Application.Command.Env
import Application.Command.Error (AppError)
import Application.Command.Run (commitCommands)
import Application.Port.Evidence.ImportOriginal
import Domain.Book (BookCommand (..), BookState, bookStorage)
import Domain.Shared.Actor (actorNameText)

import Domain.Evidence qualified as E
import Domain.Preservation qualified as P
import Domain.Storage qualified as S


acquireOriginal
    :: CommandEnv -> BookState -> ImportOriginalRequest -> Either AppError (Committed E.EvidenceId)
acquireOriginal env state (ImportOriginalRequest e input fields disk locator) =
    fmap (e <$) $
        commitCommands
            env
            state
            ( WriteEvidence (E.AcquireEvidence e input)
                :| ( [WriteEvidence (E.ConfirmDocumentFields e fields) | fields /= E.noDocumentFields]
                        <> [WritePreservation (P.ClassifyEvidence e Nothing)]
                        <> [WriteStorage (S.RegisterStorage storage disk) | isNothing existing]
                        <> [ WriteStorage (S.RegisterLocation location details now)
                           , WriteStorage (S.RecordVerification verification)
                           ]
                   )
            )
    where
        existing = find ((== S.identity disk) . S.identity . S.storageInput) (S.findAllStorage (bookStorage state))
        storage = maybe (freshId 1 env) S.storageId existing
        location = freshId 2 env
        now = envRecordedAt env
        custodian = actorNameText (envActor env)
        details = S.LocationInput e (E.eiArtifact input) storage locator custodian 0
        hash = Just (E.eiHash input)
        verification =
            S.Verification
                (freshId 3 env)
                location
                S.ContentHashVerified
                now
                (envActor env)
                "sha256/evidence/1"
                hash
                hash
                S.Passed
