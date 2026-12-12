{-# LANGUAGE TemplateHaskell #-}

{- | 文言：科目の使用再開（FR-ACC-004 AC-096）。
文言の正本は @messages/chart/reactivate-account/@ の JSON 定義。
-}
module Interface.Catalog.Chart.ReactivateAccount
    ( reactivateAccountTitle
    , reactivateAccountFieldLabel
    , reactivateAccountDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Chart.ReactivateAccount (ReactivateAccountField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/chart/reactivate-account"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


reactivateAccountTitle :: Language -> Text
reactivateAccountTitle lang = title (localeOf lang)


reactivateAccountFieldLabel :: Language -> ReactivateAccountField -> Text
reactivateAccountFieldLabel lang = \case
    ReactivateAccountAccount -> fieldAccount (localeOf lang)
    ReactivateAccountReason -> fieldReason (localeOf lang)


reactivateAccountDoneText :: Language -> Text -> Text
reactivateAccountDoneText lang = done (localeOf lang)
