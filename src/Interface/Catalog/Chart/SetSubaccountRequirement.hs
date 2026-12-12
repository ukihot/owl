{-# LANGUAGE TemplateHaskell #-}

{- | 文言：補助科目の指定（FR-MST-003）。
文言の正本は @messages/chart/set-subaccount-requirement/@ の JSON 定義。
-}
module Interface.Catalog.Chart.SetSubaccountRequirement
    ( setSubaccountRequirementTitle
    , setSubaccountRequirementFieldLabel
    , setSubaccountRequirementDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Chart.SetSubaccountRequirement (SetSubaccountRequirementField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/chart/set-subaccount-requirement"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


setSubaccountRequirementTitle :: Language -> Text
setSubaccountRequirementTitle lang = title (localeOf lang)


setSubaccountRequirementFieldLabel :: Language -> SetSubaccountRequirementField -> Text
setSubaccountRequirementFieldLabel lang = \case
    SetSubaccountRequirementAccount -> fieldAccount (localeOf lang)
    SetSubaccountRequirementRequired -> fieldRequired (localeOf lang)
    SetSubaccountRequirementReason -> fieldReason (localeOf lang)


setSubaccountRequirementDoneText :: Language -> Text -> Text
setSubaccountRequirementDoneText lang = done (localeOf lang)
