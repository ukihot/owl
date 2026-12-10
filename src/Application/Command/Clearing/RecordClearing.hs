-- | 消込の記録（FR-CLR-001〜004）。過剰消込などの判断はドメインが行う。
module Application.Command.Clearing.RecordClearing
    ( recordClearing
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Clearing.RecordClearing
import Application.Port.Resolve.Input (resolveClearingInput)
import Application.Port.Resolve.Reference (displayClearingIn)
import Domain.Book (BookCommand (..), BookState, bookClearing)
import Domain.Clearing (ClearingCommand (..))


recordClearing
    :: CommandEnv
    -> BookState
    -> RecordClearingRequest
    -> Either AppError (Committed RecordClearingResponse)
recordClearing env state request = do
    input <- requested (resolveClearingInput state request)
    committed <- commitCommands env state (WriteClearing (RecordClearing clearing input) :| [])
    pure (respond committed (RecordClearingResponse . flip displayClearingIn clearing . bookClearing))
    where
        clearing = freshId 1 env
