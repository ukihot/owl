{-# LANGUAGE TemplateHaskell #-}

{- | 文言：取引先の追加（FR-MST-004）。
文言の正本は @messages/master/register-counterparty/@ の JSON 定義。
-}
module Interface.Catalog.Master.RegisterCounterparty
    ( registerCounterpartyTitle
    , registerCounterpartyFieldLabel
    , registerCounterpartyDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.RegisterCounterparty (RegisterCounterpartyField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/register-counterparty"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


registerCounterpartyTitle :: Language -> Text
registerCounterpartyTitle lang = title (localeOf lang)


registerCounterpartyFieldLabel :: Language -> RegisterCounterpartyField -> Text
registerCounterpartyFieldLabel lang = \case
    RegisterCounterpartyName -> fieldRegisterCounterpartyName (localeOf lang)
    RegisterCounterpartyKana -> fieldRegisterCounterpartyKana (localeOf lang)
    RegisterCounterpartyRegistration -> fieldRegisterCounterpartyRegistration (localeOf lang)
    RegisterCounterpartyRoles -> fieldRegisterCounterpartyRoles (localeOf lang)


registerCounterpartyDoneText :: Language -> Text -> Text
registerCounterpartyDoneText lang = done (localeOf lang)
