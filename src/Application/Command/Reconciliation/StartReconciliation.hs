-- | 口座照合の開始（FR-REC-001）。明細の残高を手入力する場合は、根拠の証憑を必須とする。
module Application.Command.Reconciliation.StartReconciliation
    ( startReconciliation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Reconciliation.StartReconciliation
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference
    ( displayReconciliationIn
    , resolveEvidence
    , resolveImport
    , resolveReconciliation
    )
import Application.Port.Resolve.Value (resolveAccount, resolveDateRange)
import Domain.Book
    ( BookCommand (..)
    , BookState
    , bookChart
    , bookEvidence
    , bookIngestion
    , bookReconciliation
    )
import Domain.Reconciliation (ManualBalance (..), ReconciliationCommand (..))
import Domain.Shared.Money (Currency (..), Money (..))


startReconciliation
    :: CommandEnv
    -> BookState
    -> StartReconciliationRequest
    -> Either AppError (Committed StartReconciliationResponse)
startReconciliation env state request = do
    (account, sources, coverage, balance, replaces) <-
        requested
            ( (,,,,)
                <$> resolved (resolveAccount (bookChart state) (stAccount request))
                <*> traverse (resolved . resolveImport (bookIngestion state)) (stImports request)
                <*> resolved (uncurry resolveDateRange (stCoverage request))
                <*> traverse statementBalance (stBalance request)
                <*> traverse (resolved . resolveReconciliation (bookReconciliation state)) (stReplaces request)
            )
    committed <-
        commitCommands env state $
            WriteReconciliation (StartReconciliation reconciliation account sources coverage balance replaces)
                :| []
    pure
        ( respond
            committed
            (StartReconciliationResponse . flip displayReconciliationIn reconciliation . bookReconciliation)
        )
    where
        reconciliation = freshId 1 env
        statementBalance b =
            ManualBalance (sbDate b) (Money JPY (sbAmount b))
                <$> resolved (resolveEvidence (bookEvidence state) (sbEvidence b))
