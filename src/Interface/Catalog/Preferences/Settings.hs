{-# LANGUAGE TemplateHaskell #-}

{- | 文言：設定の画面（設計書 11.7.2）。言語の名前は、どの言語の画面でもその言語自身の表記で示す。
文言の正本は @messages/preferences/settings/@ の JSON 定義。
-}
module Interface.Catalog.Preferences.Settings
    ( SettingsText (..)
    , settingsText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Interface.Catalog.Language (Language (..), localeOf)
import Interface.Preferences (Theme (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/preferences/settings"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data SettingsText
    = SettingsTitle
    | LanguageLabel
    | ThemeLabel
    | PulseLabel
    | LanguageName Language
    | ThemeName Theme
    | Seconds Int
    | SettingsSaved
    | SettingsUnreadable FilePath
    | SettingsNotSaved FilePath
    deriving stock (Eq, Show)


settingsText :: Language -> SettingsText -> Text
settingsText lang = \case
    SettingsTitle -> title locale
    LanguageLabel -> languageLabel locale
    ThemeLabel -> themeLabel locale
    PulseLabel -> pulseLabel locale
    LanguageName English -> languageNameEnglish locale
    LanguageName Japanese -> languageNameJapanese locale
    ThemeName Phosphor -> themePhosphor locale
    ThemeName Amber -> themeAmber locale
    ThemeName Retro -> themeRetro locale
    ThemeName Monochrome -> themeMonochrome locale
    Seconds n -> seconds locale n
    SettingsSaved -> saved locale
    SettingsUnreadable path -> unreadable locale (T.pack path)
    SettingsNotSaved path -> notSaved locale (T.pack path)
    where
        locale = localeOf lang
