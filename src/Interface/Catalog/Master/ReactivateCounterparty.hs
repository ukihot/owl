{-# LANGUAGE TemplateHaskell #-}

{- | 文言：取引先の使用再開（FR-MST-004 AC-096）。
文言の正本は @messages/master/reactivate-counterparty/@ の JSON 定義。
-}
module Interface.Catalog.Master.ReactivateCounterparty
    ( reactivateCounterpartyTitle
    , reactivateCounterpartyFieldLabel
    , reactivateCounterpartyDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.ReactivateCounterparty (ReactivateCounterpartyField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/reactivate-counterparty"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


reactivateCounterpartyTitle :: Language -> Text
reactivateCounterpartyTitle lang = title (localeOf lang)


reactivateCounterpartyFieldLabel :: Language -> ReactivateCounterpartyField -> Text
reactivateCounterpartyFieldLabel lang = \case
    ReactivateCounterpartyCounterparty -> fieldReactivateCounterpartyCounterparty (localeOf lang)
    ReactivateCounterpartyReason -> fieldReactivateCounterpartyReason (localeOf lang)


reactivateCounterpartyDoneText :: Language -> Text -> Text
reactivateCounterpartyDoneText lang = done (localeOf lang)
