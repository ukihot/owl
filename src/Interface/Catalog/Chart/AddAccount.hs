{-# LANGUAGE TemplateHaskell #-}

{- | 文言：科目の追加（FR-ACC-001 FR-MST-002）。
文言の正本は @messages/chart/add-account/@ の JSON 定義。
-}
module Interface.Catalog.Chart.AddAccount
    ( addAccountTitle
    , addAccountFieldLabel
    , addAccountDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Chart.AddAccount (AddAccountField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/chart/add-account"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


addAccountTitle :: Language -> Text
addAccountTitle lang = title (localeOf lang)


addAccountFieldLabel :: Language -> AddAccountField -> Text
addAccountFieldLabel lang = \case
    AddAccountCode -> fieldCode (localeOf lang)
    AddAccountName -> fieldName (localeOf lang)
    AddAccountParent -> fieldParent (localeOf lang)
    AddAccountPostable -> fieldPostable (localeOf lang)
    AddAccountContra -> fieldContra (localeOf lang)
    AddAccountOpenItem -> fieldOpenItem (localeOf lang)
    AddAccountReconcilable -> fieldReconcilable (localeOf lang)


addAccountDoneText :: Language -> Text -> Text
addAccountDoneText lang = done (localeOf lang)
