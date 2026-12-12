{-# LANGUAGE TemplateHaskell #-}

{- | 文言：科目の使用停止（FR-ACC-004 AC-096）。
文言の正本は @messages/chart/deactivate-account/@ の JSON 定義。
-}
module Interface.Catalog.Chart.DeactivateAccount
    ( deactivateAccountTitle
    , deactivateAccountFieldLabel
    , deactivateAccountDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Chart.DeactivateAccount (DeactivateAccountField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/chart/deactivate-account"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


deactivateAccountTitle :: Language -> Text
deactivateAccountTitle lang = title (localeOf lang)


deactivateAccountFieldLabel :: Language -> DeactivateAccountField -> Text
deactivateAccountFieldLabel lang = \case
    DeactivateAccountAccount -> fieldAccount (localeOf lang)
    DeactivateAccountReason -> fieldReason (localeOf lang)


deactivateAccountDoneText :: Language -> Text -> Text
deactivateAccountDoneText lang = done (localeOf lang)
