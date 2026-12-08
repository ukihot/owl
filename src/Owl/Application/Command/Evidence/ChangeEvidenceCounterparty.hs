-- | 証憑と取引先マスタの関連付けの変更（FR-MST-004）。書類の記載事項（原文）は変えない。
module Owl.Application.Command.Evidence.ChangeEvidenceCounterparty
    ( changeEvidenceCounterparty
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Evidence.ChangeEvidenceCounterparty
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference
    ( displayEvidenceIn
    , resolveCounterparty
    , resolveEvidence
    )
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookCounterparties, bookEvidence)
import Owl.Domain.Evidence (EvidenceCommand (..))


changeEvidenceCounterparty
    :: CommandEnv
    -> BookState
    -> ChangeEvidenceCounterpartyRequest
    -> Either AppError (Committed ChangeEvidenceCounterpartyResponse)
changeEvidenceCounterparty env state request = do
    (evidence, counterparty, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveEvidence (bookEvidence state) (ecEvidence request))
                <*> traverse (resolved . resolveCounterparty (bookCounterparties state)) (ecCounterparty request)
                <*> resolved (resolveReason "reason" (ecReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteEvidence (ChangeEvidenceCounterparty evidence counterparty reason) :| [])
    pure
        ( respond
            committed
            (\s -> ChangeEvidenceCounterpartyResponse (displayEvidenceIn (bookEvidence s) evidence))
        )
