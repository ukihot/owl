{-# LANGUAGE TemplateHaskell #-}

{- | 文言：補助科目の使用停止（FR-MST-003 AC-096）。
文言の正本は @messages/chart/deactivate-subaccount/@ の JSON 定義。
-}
module Interface.Catalog.Chart.DeactivateSubaccount
    ( deactivateSubaccountTitle
    , deactivateSubaccountFieldLabel
    , deactivateSubaccountDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Chart.DeactivateSubaccount (DeactivateSubaccountField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/chart/deactivate-subaccount"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


deactivateSubaccountTitle :: Language -> Text
deactivateSubaccountTitle lang = title (localeOf lang)


deactivateSubaccountFieldLabel :: Language -> DeactivateSubaccountField -> Text
deactivateSubaccountFieldLabel lang = \case
    DeactivateSubaccountAccount -> fieldAccount (localeOf lang)
    DeactivateSubaccountCode -> fieldCode (localeOf lang)
    DeactivateSubaccountReason -> fieldReason (localeOf lang)


deactivateSubaccountDoneText :: Language -> Text -> Text
deactivateSubaccountDoneText lang = done (localeOf lang)
