-- | 証憑不要・取得不能の宣言の撤回（FR-EVD-007）。宣言は撤回の理由とともに残る。
module Application.Command.Evidence.RevokeWaiver
    ( revokeWaiver
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Evidence.RevokeWaiver
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayWaiverIn, resolveWaiver)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookEvidence)
import Domain.Evidence (EvidenceCommand (..))


revokeWaiver
    :: CommandEnv -> BookState -> RevokeWaiverRequest -> Either AppError (Committed RevokeWaiverResponse)
revokeWaiver env state request = do
    (waiver, reason) <-
        requested
            ( (,)
                <$> resolved (resolveWaiver (bookEvidence state) (rwWaiver request))
                <*> resolved (resolveReason "reason" (rwReason request))
            )
    committed <- commitCommands env state (WriteEvidence (RevokeWaiver waiver reason) :| [])
    pure (respond committed (RevokeWaiverResponse . flip displayWaiverIn waiver . bookEvidence))
