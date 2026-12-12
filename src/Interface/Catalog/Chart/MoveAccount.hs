{-# LANGUAGE TemplateHaskell #-}

{- | 文言：科目の移動（FR-ACC-003 FR-MST-002）。
文言の正本は @messages/chart/move-account/@ の JSON 定義。
-}
module Interface.Catalog.Chart.MoveAccount
    ( moveAccountTitle
    , moveAccountFieldLabel
    , moveAccountDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Chart.MoveAccount (MoveAccountField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/chart/move-account"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


moveAccountTitle :: Language -> Text
moveAccountTitle lang = title (localeOf lang)


moveAccountFieldLabel :: Language -> MoveAccountField -> Text
moveAccountFieldLabel lang = \case
    MoveAccountAccount -> fieldAccount (localeOf lang)
    MoveAccountNewParent -> fieldNewParent (localeOf lang)
    MoveAccountReason -> fieldReason (localeOf lang)


moveAccountDoneText :: Language -> Text -> Text
moveAccountDoneText lang = done (localeOf lang)
