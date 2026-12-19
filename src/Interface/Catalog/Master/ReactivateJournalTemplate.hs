{-# LANGUAGE TemplateHaskell #-}

{- | 文言：仕訳辞書（FR-MST-005）。
文言の正本は @messages/master/reactivate-journal-template/@ の JSON 定義。
-}
module Interface.Catalog.Master.ReactivateJournalTemplate
    ( reactivateJournalTemplateTitle
    , reactivateJournalTemplateFieldLabel
    , reactivateJournalTemplateDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.ReactivateJournalTemplate (ReactivateJournalTemplateField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/reactivate-journal-template"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


reactivateJournalTemplateTitle :: Language -> Text
reactivateJournalTemplateTitle lang = title (localeOf lang)


reactivateJournalTemplateFieldLabel :: Language -> ReactivateJournalTemplateField -> Text
reactivateJournalTemplateFieldLabel lang = \case
    ReactivateJournalTemplateTemplate -> fieldReactivateJournalTemplateTemplate (localeOf lang)
    ReactivateJournalTemplateReason -> fieldReactivateJournalTemplateReason (localeOf lang)


reactivateJournalTemplateDoneText :: Language -> Text -> Text
reactivateJournalTemplateDoneText lang = done (localeOf lang)
