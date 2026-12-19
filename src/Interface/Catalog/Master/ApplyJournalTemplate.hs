{-# LANGUAGE TemplateHaskell #-}

{- | 文言：仕訳辞書（FR-MST-005）。
文言の正本は @messages/master/apply-journal-template/@ の JSON 定義。
-}
module Interface.Catalog.Master.ApplyJournalTemplate
    ( applyJournalTemplateTitle
    , applyJournalTemplateFieldLabel
    , applyJournalTemplateDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.ApplyJournalTemplate (ApplyJournalTemplateField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/apply-journal-template"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


applyJournalTemplateTitle :: Language -> Text
applyJournalTemplateTitle lang = title (localeOf lang)


applyJournalTemplateFieldLabel :: Language -> ApplyJournalTemplateField -> Text
applyJournalTemplateFieldLabel lang = \case
    ApplyJournalTemplateTemplate -> fieldApplyJournalTemplateTemplate (localeOf lang)
    ApplyJournalTemplateDate -> fieldApplyJournalTemplateDate (localeOf lang)
    ApplyJournalTemplateDescription -> fieldApplyJournalTemplateDescription (localeOf lang)
    ApplyJournalTemplateAmounts -> fieldApplyJournalTemplateAmounts (localeOf lang)
    ApplyJournalTemplateReason -> fieldApplyJournalTemplateReason (localeOf lang)


applyJournalTemplateDoneText :: Language -> Text -> Text
applyJournalTemplateDoneText lang = done (localeOf lang)
