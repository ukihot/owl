-- | 消込の取消（FR-CLR-009）。取り消した消込は理由とともに履歴として残る。
module Owl.Application.Command.Clearing.CancelClearing
    ( cancelClearing
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Clearing.CancelClearing
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayClearingIn, resolveClearing)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookClearing)

import Owl.Domain.Clearing qualified as Clearing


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
