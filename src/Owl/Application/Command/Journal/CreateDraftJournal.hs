-- | 手入力の仕訳下書きの作成（FR-JNL-001）。由来には手入力の理由を残す。貸借の検証は確定時に行う。
module Owl.Application.Command.Journal.CreateDraftJournal
    ( createDraftJournal
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Journal.CreateDraftJournal
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (resolveLineInput)
import Owl.Application.Port.Resolve.Reference (displayEntryIn)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Book (BookCommand (..), BookState, bookLedger)
import Owl.Domain.Ledger.Journal (DraftInput (..), JournalCommand (..), Origin (..))


createDraftJournal
    :: CommandEnv
    -> BookState
    -> CreateDraftJournalRequest
    -> Either AppError (Committed CreateDraftJournalResponse)
createDraftJournal env state request = do
    (lines', reason) <-
        requested
            ( (,)
                <$> traverse (resolveLineInput state) (cjLines request)
                <*> resolved (resolveReason "reason" (cjReason request))
            )
    let
        draft =
            DraftInput
                { diKind = cjKind request
                , diDate = cjDate request
                , diDescription = cjDescription request
                , diLines = lines'
                , diOrigin = Manual reason
                , diPostingKey = Nothing
                }
    committed <- commitCommands env state (WriteJournal (CreateDraft entry draft) :| [])
    pure (respond committed (CreateDraftJournalResponse . flip displayEntryIn entry . bookLedger))
    where
        entry = freshId 1 env
