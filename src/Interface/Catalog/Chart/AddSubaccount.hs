{-# LANGUAGE TemplateHaskell #-}

{- | 文言：補助科目の追加（FR-MST-003）。
文言の正本は @messages/chart/add-subaccount/@ の JSON 定義。
-}
module Interface.Catalog.Chart.AddSubaccount
    ( addSubaccountTitle
    , addSubaccountFieldLabel
    , addSubaccountDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Chart.AddSubaccount (AddSubaccountField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/chart/add-subaccount"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


addSubaccountTitle :: Language -> Text
addSubaccountTitle lang = title (localeOf lang)


addSubaccountFieldLabel :: Language -> AddSubaccountField -> Text
addSubaccountFieldLabel lang = \case
    AddSubaccountAccount -> fieldAccount (localeOf lang)
    AddSubaccountCode -> fieldCode (localeOf lang)
    AddSubaccountName -> fieldName (localeOf lang)


addSubaccountDoneText :: Language -> Text -> Text
addSubaccountDoneText lang = done (localeOf lang)
