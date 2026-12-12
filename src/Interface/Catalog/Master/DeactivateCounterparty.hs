{-# LANGUAGE TemplateHaskell #-}

{- | 文言：取引先の使用停止（FR-MST-004 AC-096）。
文言の正本は @messages/master/deactivate-counterparty/@ の JSON 定義。
-}
module Interface.Catalog.Master.DeactivateCounterparty
    ( deactivateCounterpartyTitle
    , deactivateCounterpartyFieldLabel
    , deactivateCounterpartyDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.DeactivateCounterparty (DeactivateCounterpartyField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/deactivate-counterparty"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


deactivateCounterpartyTitle :: Language -> Text
deactivateCounterpartyTitle lang = title (localeOf lang)


deactivateCounterpartyFieldLabel :: Language -> DeactivateCounterpartyField -> Text
deactivateCounterpartyFieldLabel lang = \case
    DeactivateCounterpartyCounterparty -> fieldDeactivateCounterpartyCounterparty (localeOf lang)
    DeactivateCounterpartyReason -> fieldDeactivateCounterpartyReason (localeOf lang)


deactivateCounterpartyDoneText :: Language -> Text -> Text
deactivateCounterpartyDoneText lang = done (localeOf lang)
