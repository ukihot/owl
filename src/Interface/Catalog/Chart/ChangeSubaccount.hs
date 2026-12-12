{-# LANGUAGE TemplateHaskell #-}

{- | 文言：補助科目の変更（FR-MST-003）。
文言の正本は @messages/chart/change-subaccount/@ の JSON 定義。
-}
module Interface.Catalog.Chart.ChangeSubaccount
    ( changeSubaccountTitle
    , changeSubaccountFieldLabel
    , changeSubaccountDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Chart.ChangeSubaccount (ChangeSubaccountField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/chart/change-subaccount"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


changeSubaccountTitle :: Language -> Text
changeSubaccountTitle lang = title (localeOf lang)


changeSubaccountFieldLabel :: Language -> ChangeSubaccountField -> Text
changeSubaccountFieldLabel lang = \case
    ChangeSubaccountAccount -> fieldAccount (localeOf lang)
    ChangeSubaccountCode -> fieldCode (localeOf lang)
    ChangeSubaccountNewCode -> fieldNewCode (localeOf lang)
    ChangeSubaccountNewName -> fieldNewName (localeOf lang)
    ChangeSubaccountReason -> fieldReason (localeOf lang)


changeSubaccountDoneText :: Language -> Text -> Text
changeSubaccountDoneText lang = done (localeOf lang)
