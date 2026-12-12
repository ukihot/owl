{-# LANGUAGE TemplateHaskell #-}

{- | 文言：主たる拠点の切替（FR-MST-001）。
文言の正本は @messages/master/set-primary-office/@ の JSON 定義。
-}
module Interface.Catalog.Master.SetPrimaryOffice
    ( setPrimaryOfficeTitle
    , setPrimaryOfficeFieldLabel
    , setPrimaryOfficeDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.SetPrimaryOffice (SetPrimaryOfficeField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/set-primary-office"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


setPrimaryOfficeTitle :: Language -> Text
setPrimaryOfficeTitle lang = title (localeOf lang)


setPrimaryOfficeFieldLabel :: Language -> SetPrimaryOfficeField -> Text
setPrimaryOfficeFieldLabel lang = \case
    SetPrimaryOfficeOffice -> fieldSetPrimaryOfficeOffice (localeOf lang)
    SetPrimaryOfficeReason -> fieldSetPrimaryOfficeReason (localeOf lang)


setPrimaryOfficeDoneText :: Language -> Text -> Text
setPrimaryOfficeDoneText lang = done (localeOf lang)
