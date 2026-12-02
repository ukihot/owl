-- | 証憑の登録（FR-EVD-001, FR-EVD-002）。同じ内容の重複はドメインが拒否する。
module Owl.Application.Command.Evidence.RegisterEvidence
    ( registerEvidence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Evidence.RegisterEvidence
import Owl.Application.Port.Resolve.Input (resolveEvidenceInput)
import Owl.Application.Port.Resolve.Reference (displayEvidenceIn)
import Owl.Domain.Book (BookCommand (..), BookState, bookEvidence)
import Owl.Domain.Evidence (EvidenceCommand (..))


registerEvidence
    :: CommandEnv
    -> BookState
    -> RegisterEvidenceRequest
    -> Either AppError (Committed RegisterEvidenceResponse)
registerEvidence env state request = do
    input <- requested (resolveEvidenceInput request)
    committed <- commitCommands env state (WriteEvidence (RegisterEvidence evidence input) :| [])
    pure (respond committed (RegisterEvidenceResponse . flip displayEvidenceIn evidence . bookEvidence))
    where
        evidence = freshId 1 env
