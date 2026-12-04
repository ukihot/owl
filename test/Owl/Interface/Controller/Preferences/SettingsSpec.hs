-- | コントローラー：設定の画面のキー操作（UX-019）。
module Owl.Interface.Controller.Preferences.SettingsSpec (spec) where

import Test.Hspec

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Preferences.Settings
import Owl.Interface.Preferences


spec :: Spec
spec = do
    describe "adjust" $ do
        it "UX-019 steps the language and wraps around at both ends" $ do
            map prefLanguage (take 3 (iterate (adjust LanguageRow Next) defaultPreferences))
                `shouldBe` [English, Japanese, English]
            prefLanguage (adjust LanguageRow Previous defaultPreferences) `shouldBe` Japanese
        it "steps the theme through every theme" $
            map prefTheme (take 4 (iterate (adjust ThemeRow Next) defaultPreferences))
                `shouldBe` [Phosphor, Amber, Monochrome, Phosphor]
        it "steps the pulse seconds through the choices in order and wraps around" $ do
            let
                from2 = defaultPreferences {prefPulseSeconds = 2}
            map prefPulseSeconds (take (length pulseChoices + 1) (iterate (adjust PulseRow Next) from2))
                `shouldBe` pulseChoices <> [2]
            prefPulseSeconds (adjust PulseRow Previous from2) `shouldBe` 30
        it "changes only the selected row" $ do
            let
                p = adjust PulseRow Next defaultPreferences
            (prefLanguage p, prefTheme p)
                `shouldBe` (prefLanguage defaultPreferences, prefTheme defaultPreferences)
            prefPulseSeconds (adjust LanguageRow Next defaultPreferences)
                `shouldBe` prefPulseSeconds defaultPreferences
        it "puts a duration that is not a choice back on the first choice" $
            prefPulseSeconds (adjust PulseRow Next defaultPreferences {prefPulseSeconds = 7}) `shouldBe` 2
    describe "moveRow" $ do
        it "moves down and up through the rows" $ do
            map (moveRow Next) [LanguageRow, ThemeRow] `shouldBe` [ThemeRow, PulseRow]
            map (moveRow Previous) [ThemeRow, PulseRow] `shouldBe` [LanguageRow, ThemeRow]
        it "stops at the ends instead of wrapping" $ do
            moveRow Next PulseRow `shouldBe` PulseRow
            moveRow Previous LanguageRow `shouldBe` LanguageRow
