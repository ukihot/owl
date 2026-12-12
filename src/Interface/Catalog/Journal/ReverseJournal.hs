{-# LANGUAGE TemplateHaskell #-}

{- | 文言：仕訳の取消（FR-COR-001）。
文言の正本は @messages/journal/reverse-journal/@ の JSON 定義。
-}
module Interface.Catalog.Journal.ReverseJournal
    ( reverseJournalTitle
    , reversalFieldLabel
    , reversedText
    , cancelledClearingText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Journal.ReverseJournal (ReversalField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/journal/reverse-journal"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


reverseJournalTitle :: Language -> Text
reverseJournalTitle lang = title (localeOf lang)


reversalFieldLabel :: Language -> ReversalField -> Text
reversalFieldLabel lang = \case
    EntryField -> fieldEntry locale
    ReversalDateField -> fieldDate locale
    ReversalReasonField -> fieldReason locale
    CancelClearingsField -> fieldCancelClearings locale
    where
        locale = localeOf lang


reversedText :: Language -> Text -> Text
reversedText lang = reversed (localeOf lang)


-- | 一緒に取り消した消込（J10）。
cancelledClearingText :: Language -> Text -> Text
cancelledClearingText lang = cancelledClearing (localeOf lang)
