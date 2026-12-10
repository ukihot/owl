-- | 消込の訂正（FR-CLR-010）。元の消込を取り消し、置き換える新しい消込を同じ Tx で記録する。
module Application.Command.Clearing.CorrectClearing
    ( correctClearing
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Clearing.CorrectClearing
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveClearingInput)
import Application.Port.Resolve.Reference (displayClearingIn, resolveClearing)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookClearing)
import Domain.Clearing (ClearingCommand (..))


correctClearing
    :: CommandEnv
    -> BookState
    -> CorrectClearingRequest
    -> Either AppError (Committed CorrectClearingResponse)
correctClearing env state request = do
    (old, input, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveClearing (bookClearing state) (coClearing request))
                <*> resolveClearingInput state (coContent request)
                <*> resolved (resolveReason "reason" (coReason request))
            )
    committed <- commitCommands env state (WriteClearing (CorrectClearing old new input reason) :| [])
    pure $
        respond committed $ \after ->
            CorrectClearingResponse
                (displayClearingIn (bookClearing after) old)
                (displayClearingIn (bookClearing after) new)
    where
        new = freshId 1 env
