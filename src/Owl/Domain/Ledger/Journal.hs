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
    | -- | 差額修正を作って転記する。由来は 'AdjustmentOf'（K5）
      Adjust EntryId DraftInput
    | -- | グループの各仕訳の反対仕訳の識別子（'correctionGroup' の順）、訂正仕訳の識別子、訂正仕訳。由来は 'CorrectionOf'（K2）
      Correct [EntryId] EntryId DraftInput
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
            <$ validateNone
                ( validateNoActiveAdjustments ledger t
                    <> validateNoActiveClearings ctx t
                    <> validatePosting ctx ledger rev []
                )
    Adjust new di -> do
        root <- case diOrigin di of
            AdjustmentOf t _ -> Right t
            _ -> Left [OriginKindMismatch]
        _ <- findExisting root >>= validateAmendable
        validateUnusedId new
        entry <- createAmendment new di
        [JournalDrafted entry, JournalPosted new] <$ validateNone (validatePosting ctx ledger entry [])
    Correct reversalIds new di -> do
        (root, r) <- case diOrigin di of
            CorrectionOf t r _ -> Right (t, r)
            _ -> Left [OriginKindMismatch]
        _ <- findExisting root >>= validateAmendable
        let
            group = correctionGroup root ledger
        if length reversalIds == length group then Right () else Left [CorrectionGroupMismatch group]
        mapM_ validateUnusedId (new : reversalIds)
        validateDistinct (new : reversalIds)
        members <- traverse findExisting group
        reversals <- sequence [reverseEntry i (diDate di) r m | (i, m) <- zip reversalIds members]
        entry <- createAmendment new di
        let
            reversalEvents = concat [[JournalDrafted x, JournalPosted (entryId x)] | x <- reversals]
            staged = foldl' applyEvent ledger reversalEvents
        (reversalEvents <> [JournalDrafted entry, JournalPosted new])
            <$ validateNone
                ( concatMap (validateNoActiveClearings ctx) group
                    <> concat [validatePosting ctx ledger x [] | x <- reversals]
                    <> validatePosting ctx staged entry []
                    <> [NoEffectiveChange | netEffect members == netEffect [entry]]
                )
    where
        findExisting i = maybe (Left [EntryNotFound i]) Right (findEntry i ledger)
        validateUnusedId i = maybe (Right ()) (const (Left [DuplicateEntryId i])) (findEntry i ledger)
        editDraft i f = pure . JournalDraftEdited <$> (findExisting i >>= f)
        validateNone errs = if null errs then Right () else Left errs
        validateDistinct ids = case [i | (n, i) <- zip [0 :: Int ..] ids, i `elem` take n ids] of
            [] -> Right ()
            i : _ -> Left [DuplicateEntryId i]
