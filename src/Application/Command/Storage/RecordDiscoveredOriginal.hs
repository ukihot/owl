module Application.Command.Storage.RecordDiscoveredOriginal (recordDiscoveredOriginal) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error (AppError)
import Application.Command.Run (commitCommands)
import Application.Port.Storage.RecordDiscoveredOriginal
import Domain.Book (BookCommand (..), BookState, bookEvidence)

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


recordDiscoveredOriginal
    :: CommandEnv
    -> BookState
    -> RecordDiscoveredOriginalRequest
    -> Either AppError (Committed S.LocationId)
recordDiscoveredOriginal env state request =
    fmap (location <$) $
        commitCommands
            env
            state
            ( WriteStorage (S.RegisterLocation location details now)
                :| [WriteStorage (S.RecordVerification verification)]
            )
    where
        evidence = discoveredEvidence request
        location = freshId 1 env
        now = envRecordedAt env
        artifact =
            maybe
                (freshId 3 env)
                (E.artifactId . E.originalArtifact)
                (E.findEvidence evidence (bookEvidence state))
        details =
            S.LocationInput
                evidence
                artifact
                (discoveredStorage request)
                (discoveredLocator request)
                (discoveredCustodian request)
                0
        result
            | discoveredObserved request == discoveredExpected request = S.Passed
            | otherwise = S.Failed S.HashMismatch
        verification =
            S.Verification
                (freshId 2 env)
                location
                S.ContentHashVerified
                now
                (envActor env)
                "sha256/evidence/1"
                (Just (discoveredExpected request))
                (Just (discoveredObserved request))
                result
