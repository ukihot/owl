-- | 文言：仕訳の取消（FR-COR-001）。
module Owl.Interface.Catalog.Journal.ReverseJournal
    ( reverseJournalTitle
    , reversalFieldLabel
    , reversedText
    , cancelledClearingText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Journal.ReverseJournal (ReversalField (..))


reverseJournalTitle :: Language -> Text
reverseJournalTitle = \case
    English -> "Reverse a journal entry"
    Japanese -> "仕訳の取消"


reversalFieldLabel :: Language -> ReversalField -> Text
reversalFieldLabel = \case
    English -> \case
        EntryField -> "Entry"
        ReversalDateField -> "Date"
        ReversalReasonField -> "Reason"
        CancelClearingsField -> "Cancel clearings"
    Japanese -> \case
        EntryField -> "仕訳"
        ReversalDateField -> "取消の日付"
        ReversalReasonField -> "理由"
        CancelClearingsField -> "消込も取り消す"


reversedText :: Language -> Text -> Text
reversedText = \case
    English -> \entry -> "Reversed by journal entry " <> entry <> "."
    Japanese -> \entry -> "仕訳 " <> entry <> " で取り消しました。"


-- | 一緒に取り消した消込（J10）。
cancelledClearingText :: Language -> Text -> Text
cancelledClearingText = \case
    English -> \clearing -> "Also cancelled clearing " <> clearing <> "."
    Japanese -> \clearing -> "消込 " <> clearing <> " も取り消しました。"
