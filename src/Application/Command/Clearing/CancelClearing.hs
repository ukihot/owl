-- | 消込の取消（FR-CLR-009）。取り消した消込は理由とともに履歴として残る。
module Application.Command.Clearing.CancelClearing
    ( cancelClearing
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Clearing.CancelClearing
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayClearingIn, resolveClearing)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookClearing)

import Domain.Clearing qualified as Clearing


cancelClearing
    :: CommandEnv
    -> BookState
    -> CancelClearingRequest
    -> Either AppError (Committed CancelClearingResponse)
cancelClearing env state request = do
    (clearing, reason) <-
        requested
            ( (,)
                <$> resolved (resolveClearing (bookClearing state) (ccClearing request))
                <*> resolved (resolveReason "reason" (ccReason request))
            )
    committed <-
        commitCommands env state (WriteClearing (Clearing.CancelClearing clearing reason) :| [])
    pure
        ( respond
            committed
            (\after -> CancelClearingResponse (displayClearingIn (bookClearing after) clearing))
        )
