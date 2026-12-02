-- | 証憑不要・取得不能の宣言（FR-EVD-007, FR-TRC-025）。理由を必須とする。
module Owl.Application.Command.Evidence.WaiveEvidence
    ( waiveEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Evidence.WaiveEvidence
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayWaiverIn, resolveSubject)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookEvidence)

import Owl.Domain.Evidence qualified as Evidence


waiveEvidence
    :: CommandEnv -> BookState -> WaiveEvidenceRequest -> Either AppError (Committed WaiveEvidenceResponse)
waiveEvidence env state request = do
    (subject, reason) <-
        requested
            ( (,)
                <$> resolved (resolveSubject state (weSubject request))
                <*> resolved (resolveReason "reason" (weReason request))
            )
    let
        waiver = freshId 1 env
    committed <-
        commitCommands
            env
            state
            (WriteEvidence (Evidence.WaiveEvidence waiver subject (weKind request) reason) :| [])
    pure (respond committed (WaiveEvidenceResponse . flip displayWaiverIn waiver . bookEvidence))
