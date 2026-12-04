-- | プレゼンター：設定の画面と、設定の保存・読み込みの知らせ（UX-019, NFR-REL-005）。
module Owl.Interface.Presenter.Preferences.SettingsSpec (spec) where

import Test.Hspec

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Catalog.Preferences.Settings (SettingsText (..), settingsText)
import Owl.Interface.Controller.Preferences.Settings (SettingsRow (..))
import Owl.Interface.Preferences
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))
import Owl.Interface.Presenter.Preferences.Settings
import Support.AppFixtures (mentions)


spec :: Spec
spec = do
    describe "presentSettings" $ do
        it "UX-019 shows every setting with its current value and marks the selected row" $ do
            let
                screen = presentSettings ThemeRow (Preferences English Amber 15)
            settingsTitle screen `shouldBe` "Settings"
            [(lineLabel l, lineValue l, lineSelected l) | l <- settingsLines screen]
                `shouldBe` [ ("Language", "English", False)
                           , ("Color theme", "amber", True)
                           , ("Network lines last", "15 s", False)
                           ]
        it "UX-019 speaks the language being chosen, so the choice can be checked on the spot" $ do
            let
                screen = presentSettings LanguageRow (Preferences Japanese Phosphor 6)
            settingsTitle screen `shouldBe` "設定"
            map lineValue (settingsLines screen) `shouldBe` ["日本語", "燐光グリーン", "6 秒"]
        it "names each language in that language whatever the screen's language" $
            [settingsText screen (LanguageName l) | screen <- [English, Japanese], l <- [English, Japanese]]
                `shouldBe` ["English", "日本語", "English", "日本語"]
    describe "notices" $ do
        it "tells that the settings were saved" $
            noticeTone (presentSaved Japanese) `shouldBe` Succeeded
        it "NFR-REL-005 does not swap an unreadable settings file for the defaults silently" $ do
            let
                notice = presentPreferencesError English (PreferencesUnreadable "C:/owl/settings.json")
            noticeTone notice `shouldBe` Failed
            notice `shouldSatisfy` mentions "settings.json"
            notice `shouldSatisfy` mentions "defaults"
        it "says that settings that could not be saved last only until owl quits" $ do
            let
                notice = presentPreferencesError Japanese (PreferencesNotSaved "C:/owl/settings.json")
            noticeTone notice `shouldBe` Failed
            notice `shouldSatisfy` mentions "終了するまで"
