{-# LANGUAGE TemplateHaskell #-}

{- | 文言：仕訳辞書（FR-MST-005）。
文言の正本は @messages/master/register-journal-template/@ の JSON 定義。
-}
module Interface.Catalog.Master.RegisterJournalTemplate
    ( registerJournalTemplateTitle
    , registerJournalTemplateFieldLabel
    , registerJournalTemplateDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.RegisterJournalTemplate (RegisterJournalTemplateField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/register-journal-template"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


registerJournalTemplateTitle :: Language -> Text
registerJournalTemplateTitle lang = title (localeOf lang)


registerJournalTemplateFieldLabel :: Language -> RegisterJournalTemplateField -> Text
registerJournalTemplateFieldLabel lang = \case
    RegisterJournalTemplateName -> fieldRegisterJournalTemplateName (localeOf lang)
    RegisterJournalTemplateSearchTerms -> fieldRegisterJournalTemplateSearchTerms (localeOf lang)
    RegisterJournalTemplateDescription -> fieldRegisterJournalTemplateDescription (localeOf lang)
    RegisterJournalTemplateLines -> fieldRegisterJournalTemplateLines (localeOf lang)


registerJournalTemplateDoneText :: Language -> Text -> Text
registerJournalTemplateDoneText lang = done (localeOf lang)
