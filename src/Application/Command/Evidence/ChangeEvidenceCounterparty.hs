-- | 証憑と取引先マスタの関連付けの変更（FR-MST-004）。書類の記載事項（原文）は変えない。
module Application.Command.Evidence.ChangeEvidenceCounterparty
    ( changeEvidenceCounterparty
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Evidence.ChangeEvidenceCounterparty
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference
    ( displayEvidenceIn
    , resolveCounterparty
    , resolveEvidence
    )
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookCounterparties, bookEvidence)
import Domain.Evidence (EvidenceCommand (..))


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
