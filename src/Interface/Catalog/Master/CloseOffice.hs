{-# LANGUAGE TemplateHaskell #-}

{- | 文言：拠点の閉鎖（FR-MST-001）。
文言の正本は @messages/master/close-office/@ の JSON 定義。
-}
module Interface.Catalog.Master.CloseOffice
    ( closeOfficeTitle
    , closeOfficeFieldLabel
    , closeOfficeDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Master.CloseOffice (CloseOfficeField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/master/close-office"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


closeOfficeTitle :: Language -> Text
closeOfficeTitle lang = title (localeOf lang)


closeOfficeFieldLabel :: Language -> CloseOfficeField -> Text
closeOfficeFieldLabel lang = \case
    CloseOfficeOffice -> fieldCloseOfficeOffice (localeOf lang)
    CloseOfficeClosedOn -> fieldCloseOfficeClosedOn (localeOf lang)
    CloseOfficeSuccessor -> fieldCloseOfficeSuccessor (localeOf lang)
    CloseOfficeReason -> fieldCloseOfficeReason (localeOf lang)


closeOfficeDoneText :: Language -> Text -> Text
closeOfficeDoneText lang = done (localeOf lang)
