-- | 消込の記録（FR-CLR-001〜004）。過剰消込などの判断はドメインが行う。
module Owl.Application.Command.Clearing.RecordClearing
    ( recordClearing
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Clearing.RecordClearing
import Owl.Application.Port.Resolve.Input (resolveClearingInput)
import Owl.Application.Port.Resolve.Reference (displayClearingIn)
import Owl.Domain.Book (BookCommand (..), BookState, bookClearing)
import Owl.Domain.Clearing (ClearingCommand (..))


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
