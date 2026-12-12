{-# LANGUAGE TemplateHaskell #-}

{- | 文言：拠点の変更（FR-MST-001）。
文言の正本は @messages/master/change-office/@ の JSON 定義。
-}
module Interface.Catalog.Master.ChangeOffice
    ( changeOfficeTitle
    , changeOfficeFieldLabel
    , changeOfficeDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.ChangeOffice (ChangeOfficeField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/change-office"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


changeOfficeTitle :: Language -> Text
changeOfficeTitle lang = title (localeOf lang)


changeOfficeFieldLabel :: Language -> ChangeOfficeField -> Text
changeOfficeFieldLabel lang = \case
    ChangeOfficeOffice -> fieldChangeOfficeOffice (localeOf lang)
    ChangeOfficeName -> fieldChangeOfficeName (localeOf lang)
    ChangeOfficePostalCode -> fieldChangeOfficePostalCode (localeOf lang)
    ChangeOfficeAddress -> fieldChangeOfficeAddress (localeOf lang)
    ChangeOfficeOpenedOn -> fieldChangeOfficeOpenedOn (localeOf lang)
    ChangeOfficeReason -> fieldChangeOfficeReason (localeOf lang)


changeOfficeDoneText :: Language -> Text -> Text
changeOfficeDoneText lang = done (localeOf lang)
