{-# LANGUAGE TemplateHaskell #-}

{- | 文言：補助科目の使用再開（FR-MST-003 AC-096）。
文言の正本は @messages/chart/reactivate-subaccount/@ の JSON 定義。
-}
module Interface.Catalog.Chart.ReactivateSubaccount
    ( reactivateSubaccountTitle
    , reactivateSubaccountFieldLabel
    , reactivateSubaccountDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Chart.ReactivateSubaccount (ReactivateSubaccountField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/chart/reactivate-subaccount"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


reactivateSubaccountTitle :: Language -> Text
reactivateSubaccountTitle lang = title (localeOf lang)


reactivateSubaccountFieldLabel :: Language -> ReactivateSubaccountField -> Text
reactivateSubaccountFieldLabel lang = \case
    ReactivateSubaccountAccount -> fieldAccount (localeOf lang)
    ReactivateSubaccountCode -> fieldCode (localeOf lang)
    ReactivateSubaccountReason -> fieldReason (localeOf lang)


reactivateSubaccountDoneText :: Language -> Text -> Text
reactivateSubaccountDoneText lang = done (localeOf lang)
