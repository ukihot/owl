{-# LANGUAGE TemplateHaskell #-}

{- | 文言：拠点の追加（FR-MST-001）。
文言の正本は @messages/master/register-office/@ の JSON 定義。
-}
module Interface.Catalog.Master.RegisterOffice
    ( registerOfficeTitle
    , registerOfficeFieldLabel
    , registerOfficeDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.RegisterOffice (RegisterOfficeField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/register-office"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


registerOfficeTitle :: Language -> Text
registerOfficeTitle lang = title (localeOf lang)


registerOfficeFieldLabel :: Language -> RegisterOfficeField -> Text
registerOfficeFieldLabel lang = \case
    RegisterOfficeName -> fieldRegisterOfficeName (localeOf lang)
    RegisterOfficePostalCode -> fieldRegisterOfficePostalCode (localeOf lang)
    RegisterOfficeAddress -> fieldRegisterOfficeAddress (localeOf lang)
    RegisterOfficeOpenedOn -> fieldRegisterOfficeOpenedOn (localeOf lang)


registerOfficeDoneText :: Language -> Text -> Text
registerOfficeDoneText lang = done (localeOf lang)
