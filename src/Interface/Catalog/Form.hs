{-# LANGUAGE TemplateHaskell #-}

{- | 文言：入力欄の共通部分（読めない欄の知らせと操作の案内）。
文言の正本は @messages/form/@ の JSON 定義。
-}
module Interface.Catalog.Form
    ( fieldErrorText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Form (FieldProblem (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/form"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 欄の名前と、読めなかった理由。
fieldErrorText :: Language -> Text -> FieldProblem -> Text
fieldErrorText lang label = \case
    Missing -> missing locale label
    NotADate -> notADate locale label
    NotAnAmount -> notAnAmount locale label
    NotOneOf names -> notOneOf locale (T.intercalate (choiceSeparator locale) names) label
    NotTemplateLines -> notTemplateLines locale label
    NotTemplateAmounts -> notTemplateAmounts locale label
    where
        locale = localeOf lang
