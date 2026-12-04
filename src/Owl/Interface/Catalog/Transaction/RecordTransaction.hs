-- | 文言：単純な取引の一括記録（要件 7.1）。
module Owl.Interface.Catalog.Transaction.RecordTransaction
    ( recordTransactionTitle
    , transactionFieldLabel
    , recordedText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Transaction.RecordTransaction (TransactionField (..))


recordTransactionTitle :: Language -> Text
recordTransactionTitle = \case
    English -> "Record a transaction"
    Japanese -> "取引の記録"


transactionFieldLabel :: Language -> TransactionField -> Text
transactionFieldLabel = \case
    English -> \case
        KindField -> "Kind"
        DateField -> "Date"
        DescriptionField -> "Description"
        CounterpartyField -> "Counterparty"
        AmountField -> "Amount"
        DebitField -> "Debit account"
        CreditField -> "Credit account"
        TreatmentField -> "Treatment"
        ReasonField -> "Reason"
        ManualReasonField -> "Why entered by hand"
        PostField -> "Post"
    Japanese -> \case
        KindField -> "種類"
        DateField -> "日付"
        DescriptionField -> "摘要"
        CounterpartyField -> "取引先"
        AmountField -> "金額"
        DebitField -> "借方の科目"
        CreditField -> "貸方の科目"
        TreatmentField -> "会計処理"
        ReasonField -> "処理の理由"
        ManualReasonField -> "手入力の理由"
        PostField -> "確定する"


-- | 別々に作られた事実・判断・仕訳の短縮 ID と、仕訳を確定したか（UX-006）。
recordedText :: Language -> Text -> Text -> Text -> Bool -> Text
recordedText = \case
    English -> \fact decision entry posted ->
        "Recorded fact "
            <> fact
            <> ", decision "
            <> decision
            <> " and journal entry "
            <> entry
            <> if posted then " (posted)." else " (draft, not posted)."
    Japanese -> \fact decision entry posted ->
        "事実 "
            <> fact
            <> "・判断 "
            <> decision
            <> "・仕訳 "
            <> entry
            <> if posted then " を記録しました（確定済み）。" else " を記録しました（下書き。確定していません）。"
