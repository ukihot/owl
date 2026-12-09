-- | プレゼンター：設定の画面と、設定の保存・読み込みの知らせ（設計書 11.7.2）。
module Owl.Interface.Presenter.Preferences.Settings
    ( SettingsScreen (..)
    , SettingLine (..)
    , presentSettings
    , presentSaved
    , presentPreferencesError
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Keys (hintLine, settingsKeys)
import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Preferences.Settings (SettingsText (..), settingsText)
import Owl.Interface.Controller.Keys (keyHints)
import Owl.Interface.Controller.Preferences.Settings (SettingsRow (..))
import Owl.Interface.Preferences (Preferences (..), PreferencesError (..))
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))


data SettingLine = SettingLine
    { lineLabel :: Text
    , lineValue :: Text
    , lineSelected :: Bool
    }
    deriving stock (Eq, Show)


data SettingsScreen = SettingsScreen
    { settingsTitle :: Text
    , settingsLines :: [SettingLine]
    , settingsHelp :: Text
    }
    deriving stock (Eq, Show)


-- | 編集中の設定。文言は編集中の言語で示す（選んだ言語をその場で確かめられる）。
presentSettings :: SettingsRow -> Preferences -> SettingsScreen
presentSettings selected p =
    SettingsScreen
        (say SettingsTitle)
        [ SettingLine (say (label row)) (say (value row)) (row == selected)
        | row <- [minBound .. maxBound]
        ]
        (hintLine (keyHints (settingsKeys (prefLanguage p))))
    where
        say = settingsText (prefLanguage p)
        label = \case
            LanguageRow -> LanguageLabel
            ThemeRow -> ThemeLabel
            PulseRow -> PulseLabel
        value = \case
            LanguageRow -> LanguageName (prefLanguage p)
            ThemeRow -> ThemeName (prefTheme p)
            PulseRow -> Seconds (prefPulseSeconds p)


presentSaved :: Language -> Notice
presentSaved lang = Notice Succeeded [settingsText lang SettingsSaved]


-- | 読めない・保存できない設定。黙って既定値にしない（NFR-REL-005）。
presentPreferencesError :: Language -> PreferencesError -> Notice
presentPreferencesError lang =
    Notice Failed . pure . settingsText lang . \case
        PreferencesUnreadable path -> SettingsUnreadable path
        PreferencesNotSaved path -> SettingsNotSaved path
