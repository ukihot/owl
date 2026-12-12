{-# LANGUAGE TemplateHaskell #-}

{- | 文言：単純な取引の一括記録（要件 7.1）。
文言の正本は @messages/transaction/record-transaction/@ の JSON 定義。
-}
module Interface.Catalog.Transaction.RecordTransaction
    ( recordTransactionTitle
    , transactionFieldLabel
    , recordedText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Transaction.RecordTransaction (TransactionField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/transaction/record-transaction"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


recordTransactionTitle :: Language -> Text
recordTransactionTitle lang = title (localeOf lang)


transactionFieldLabel :: Language -> TransactionField -> Text
transactionFieldLabel lang = \case
    KindField -> fieldKind locale
    DateField -> fieldDate locale
    DescriptionField -> fieldDescription locale
    CounterpartyField -> fieldCounterparty locale
    AmountField -> fieldAmount locale
    DebitField -> fieldDebit locale
    CreditField -> fieldCredit locale
    TreatmentField -> fieldTreatment locale
    ReasonField -> fieldReason locale
    ManualReasonField -> fieldManualReason locale
    PostField -> fieldPost locale
    where
        locale = localeOf lang


-- | 別々に作られた事実・判断・仕訳の短縮 ID と、仕訳を確定したか（UX-006）。
recordedText :: Language -> Text -> Text -> Text -> Bool -> Text
recordedText lang fact decision entry posted
    | posted = recordedPosted locale decision entry fact
    | otherwise = recordedDraft locale decision entry fact
    where
        locale = localeOf lang
