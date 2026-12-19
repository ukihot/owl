{-# LANGUAGE TemplateHaskell #-}

{- | 文言：仕訳辞書（FR-MST-005）。
文言の正本は @messages/master/deactivate-journal-template/@ の JSON 定義。
-}
module Interface.Catalog.Master.DeactivateJournalTemplate
    ( deactivateJournalTemplateTitle
    , deactivateJournalTemplateFieldLabel
    , deactivateJournalTemplateDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.DeactivateJournalTemplate (DeactivateJournalTemplateField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/deactivate-journal-template"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


deactivateJournalTemplateTitle :: Language -> Text
deactivateJournalTemplateTitle lang = title (localeOf lang)


deactivateJournalTemplateFieldLabel :: Language -> DeactivateJournalTemplateField -> Text
deactivateJournalTemplateFieldLabel lang = \case
    DeactivateJournalTemplateTemplate -> fieldDeactivateJournalTemplateTemplate (localeOf lang)
    DeactivateJournalTemplateReason -> fieldDeactivateJournalTemplateReason (localeOf lang)


deactivateJournalTemplateDoneText :: Language -> Text -> Text
deactivateJournalTemplateDoneText lang = done (localeOf lang)
