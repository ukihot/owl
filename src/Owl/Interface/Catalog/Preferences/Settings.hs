-- | 文言：設定の画面（設計書 11.7.2）。言語の名前は、どの言語の画面でもその言語自身の表記で示す。
module Owl.Interface.Catalog.Preferences.Settings
    ( SettingsText (..)
    , settingsText
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Preferences (Theme (..))


data SettingsText
    = SettingsTitle
    | LanguageLabel
    | ThemeLabel
    | PulseLabel
    | SettingsHelp
    | LanguageName Language
    | ThemeName Theme
    | Seconds Int
    | SettingsSaved
    | SettingsUnreadable FilePath
    | SettingsNotSaved FilePath
    deriving stock (Eq, Show)


settingsText :: Language -> SettingsText -> Text
settingsText = \case
    English -> \case
        SettingsTitle -> "Settings"
        LanguageLabel -> "Language"
        ThemeLabel -> "Color theme"
        PulseLabel -> "Network lines last"
        SettingsHelp -> "↑/↓ select   ←/→ change   Enter save   Esc cancel"
        LanguageName l -> native l
        ThemeName Phosphor -> "phosphor green"
        ThemeName Amber -> "amber"
        ThemeName Monochrome -> "monochrome"
        Seconds n -> T.pack (show n) <> " s"
        SettingsSaved -> "Settings saved."
        SettingsUnreadable path -> "The settings file cannot be read: " <> T.pack path <> ". Using the defaults."
        SettingsNotSaved path ->
            "The settings could not be saved: " <> T.pack path <> ". They apply until owl quits."
    Japanese -> \case
        SettingsTitle -> "設定"
        LanguageLabel -> "言語"
        ThemeLabel -> "カラーテーマ"
        PulseLabel -> "通信の表示の秒数"
        SettingsHelp -> "↑/↓ 選択   ←/→ 変更   Enter 保存   Esc 取消"
        LanguageName l -> native l
        ThemeName Phosphor -> "燐光グリーン"
        ThemeName Amber -> "アンバー"
        ThemeName Monochrome -> "モノクロ"
        Seconds n -> T.pack (show n) <> " 秒"
        SettingsSaved -> "設定を保存しました。"
        SettingsUnreadable path -> "設定ファイルを読めません：" <> T.pack path <> "。既定の設定を使います。"
        SettingsNotSaved path -> "設定を保存できませんでした：" <> T.pack path <> "。owl を終了するまで有効です。"
    where
        native = \case
            English -> "English"
            Japanese -> "日本語"
