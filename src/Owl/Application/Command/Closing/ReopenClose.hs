-- | 締めの再開（FR-CLS-018）。最も新しい締めだけを再開でき、締めと確定した報告は再開の理由とともに残る。
module Owl.Application.Command.Closing.ReopenClose
    ( reopenClose
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Closing.ReopenClose
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayCloseIn, resolveClose)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookClosings, emptyCheckInputs)
import Owl.Domain.Closing (ClosingCommand (..))


reopenClose
    :: CommandEnv -> BookState -> ReopenCloseRequest -> Either AppError (Committed ReopenCloseResponse)
reopenClose env state request = do
    (close, reason) <-
        requested
            ( (,)
                <$> resolved (resolveClose (bookClosings state) (roClose request))
                <*> resolved (resolveReason "reason" (roReason request))
            )
    -- 再開は検証を伴わないので、検証の入力は空でよい
    committed <-
        commitCommands env state (WriteClosing emptyCheckInputs (ReopenClose close reason) :| [])
    pure (respond committed (ReopenCloseResponse . flip displayCloseIn close . bookClosings))
