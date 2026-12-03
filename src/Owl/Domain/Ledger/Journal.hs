{- | 仕訳のコマンド処理（設計書 6.8）。

ここではコマンドをエンティティのメソッドとドメインサービスに振り分けるだけで、業務規則を持たない。
規則の置き場所：仕訳自身で判断できるもの → "Owl.Domain.Ledger.JournalEntry"、
他の集約を読む必要があるもの → "Owl.Domain.Ledger.PostingService"。
-}
module Owl.Domain.Ledger.Journal
    ( module Owl.Domain.Ledger.JournalEntry
    , module Owl.Domain.Ledger.PostingService
    , JournalCommand (..)
    , decide
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Owl.Domain.Ledger.JournalEntry
import Owl.Domain.Ledger.PostingService
import Owl.Domain.Shared.Reason


data JournalCommand
    = CreateDraft EntryId DraftInput
    | AddLine EntryId LineInput
    | EditLine EntryId Int LineInput
    | RemoveLine EntryId Int
    | EditHeader EntryId Day Text
    | DiscardDraft EntryId
    | Post EntryId [EntryId]
    | Reverse EntryId EntryId Day Reason
    deriving stock (Data, Eq, Generic, Show)


decide :: PostingContext -> JournalCommand -> LedgerState -> Either [JournalError] [JournalEvent]
decide ctx cmd ledger = case cmd of
    CreateDraft i di -> do
        validateUnusedId i
        e <- createDraftEntry i di
        pure [JournalDrafted e]
    AddLine i li -> editDraft i (addLine li)
    EditLine i n li -> editDraft i (editLine n li)
    RemoveLine i n -> editDraft i (removeLine n)
    EditHeader i d t -> editDraft i (editHeader d t)
    DiscardDraft i -> [JournalDraftDiscarded i] <$ (findExisting i >>= validateDraft)
    Post i acks -> do
        e <- findExisting i >>= validateDraft
        [JournalPosted i] <$ validateNone (validatePosting ctx ledger e acks)
    Reverse t new d r -> do
        rev <- findExisting t >>= reverseEntry new d r
        validateUnusedId new
        [JournalDrafted rev, JournalPosted new]
            <$ validateNone (validateNoActiveClearings ctx t <> validatePosting ctx ledger rev [])
    where
        findExisting i = maybe (Left [EntryNotFound i]) Right (findEntry i ledger)
        validateUnusedId i = maybe (Right ()) (const (Left [DuplicateEntryId i])) (findEntry i ledger)
        editDraft i f = pure . JournalDraftEdited <$> (findExisting i >>= f)
        validateNone errs = if null errs then Right () else Left errs
