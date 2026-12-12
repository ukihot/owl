{-# LANGUAGE TemplateHaskell #-}

{- | 文言：科目の変更（FR-ACC-003 FR-MST-002）。
文言の正本は @messages/chart/rename-account/@ の JSON 定義。
-}
module Interface.Catalog.Chart.RenameAccount
    ( renameAccountTitle
    , renameAccountFieldLabel
    , renameAccountDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Chart.RenameAccount (RenameAccountField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/chart/rename-account"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


renameAccountTitle :: Language -> Text
renameAccountTitle lang = title (localeOf lang)


renameAccountFieldLabel :: Language -> RenameAccountField -> Text
renameAccountFieldLabel lang = \case
    RenameAccountAccount -> fieldAccount (localeOf lang)
    RenameAccountNewCode -> fieldNewCode (localeOf lang)
    RenameAccountNewName -> fieldNewName (localeOf lang)
    RenameAccountReason -> fieldReason (localeOf lang)


renameAccountDoneText :: Language -> Text -> Text
renameAccountDoneText lang = done (localeOf lang)
