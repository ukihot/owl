{-# LANGUAGE TemplateHaskell #-}

{- | 文言：取引先の変更（FR-MST-004 AC-095）。
文言の正本は @messages/master/change-counterparty/@ の JSON 定義。
-}
module Interface.Catalog.Master.ChangeCounterparty
    ( changeCounterpartyTitle
    , changeCounterpartyFieldLabel
    , changeCounterpartyDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.ChangeCounterparty (ChangeCounterpartyField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/change-counterparty"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


changeCounterpartyTitle :: Language -> Text
changeCounterpartyTitle lang = title (localeOf lang)


changeCounterpartyFieldLabel :: Language -> ChangeCounterpartyField -> Text
changeCounterpartyFieldLabel lang = \case
    ChangeCounterpartyCounterparty -> fieldChangeCounterpartyCounterparty (localeOf lang)
    ChangeCounterpartyName -> fieldChangeCounterpartyName (localeOf lang)
    ChangeCounterpartyKana -> fieldChangeCounterpartyKana (localeOf lang)
    ChangeCounterpartyRegistration -> fieldChangeCounterpartyRegistration (localeOf lang)
    ChangeCounterpartyRoles -> fieldChangeCounterpartyRoles (localeOf lang)
    ChangeCounterpartyReason -> fieldChangeCounterpartyReason (localeOf lang)


changeCounterpartyDoneText :: Language -> Text -> Text
changeCounterpartyDoneText lang = done (localeOf lang)
