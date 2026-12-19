{-# LANGUAGE TemplateHaskell #-}

{- | 文言：仕訳辞書（FR-MST-005）。
文言の正本は @messages/master/change-journal-template/@ の JSON 定義。
-}
module Interface.Catalog.Master.ChangeJournalTemplate
    ( changeJournalTemplateTitle
    , changeJournalTemplateFieldLabel
    , changeJournalTemplateDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.ChangeJournalTemplate (ChangeJournalTemplateField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/change-journal-template"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


changeJournalTemplateTitle :: Language -> Text
changeJournalTemplateTitle lang = title (localeOf lang)


changeJournalTemplateFieldLabel :: Language -> ChangeJournalTemplateField -> Text
changeJournalTemplateFieldLabel lang = \case
    ChangeJournalTemplateTemplate -> fieldChangeJournalTemplateTemplate (localeOf lang)
    ChangeJournalTemplateName -> fieldChangeJournalTemplateName (localeOf lang)
    ChangeJournalTemplateSearchTerms -> fieldChangeJournalTemplateSearchTerms (localeOf lang)
    ChangeJournalTemplateDescription -> fieldChangeJournalTemplateDescription (localeOf lang)
    ChangeJournalTemplateLines -> fieldChangeJournalTemplateLines (localeOf lang)
    ChangeJournalTemplateReason -> fieldChangeJournalTemplateReason (localeOf lang)


changeJournalTemplateDoneText :: Language -> Text -> Text
changeJournalTemplateDoneText lang = done (localeOf lang)
