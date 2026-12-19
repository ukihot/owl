{- | レトロなプレゼンテーション部品と動線（brick 3.1）。
部品そのものは描画で確かめにくいので、割合・回転・罫線の選択・属性の有無と、
受理キーから生成する案内にヘルプと j/k が入ることを検証する。
-}
module Interface.View.RetroSpec (spec) where

import Brick.AttrMap (attrMapLookup)
import Brick.Keybindings (bind)
import Brick.Widgets.Border.Style (ascii, unicode, unicodeBold, unicodeRounded)
import Test.Hspec
import Test.QuickCheck (chooseInt, forAll, property)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Interface.Catalog.Keys (hintLine, journalKeys, masterKeys, settingsKeys)
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Keys (keyHints)
import Interface.Controller.Master.MasterList (MasterTab (..))
import Interface.Preferences (Theme (..))
import Interface.View.Retro (meterRatio, spinnerFrame)
import Interface.View.Theme
    ( attributes
    , badgeAttr
    , borderStyleFor
    , panelAttr
    , progressAttr
    , statusBarAttr
    )


spec :: Spec
spec = do
    describe "meterRatio（処理中の進み具合）" do
        it "clamps to the 0..1 range and treats an unknown total as no progress" do
            meterRatio 0 10 `shouldBe` 0
            meterRatio 5 10 `shouldBe` 0.5
            meterRatio 10 10 `shouldBe` 1
            meterRatio 99 10 `shouldBe` 1
            meterRatio (-3) 10 `shouldBe` 0
            meterRatio 3 0 `shouldBe` 0
            meterRatio 3 (-1) `shouldBe` 0
        it "never leaves the range" $
            property $
                forAll (chooseInt (-100, 100)) $ \done ->
                    forAll (chooseInt (-100, 100)) $ \total ->
                        let
                            ratio = meterRatio done total
                        in
                            ratio >= 0 && ratio <= 1
    describe "spinnerFrame（処理中の回転）" do
        it "cycles through distinct frames and wraps, also for negative frames" do
            let
                frames = map spinnerFrame [0 .. 7]
            length frames `shouldBe` 8
            spinnerFrame 8 `shouldBe` spinnerFrame 0
            spinnerFrame (-1) `shouldBe` spinnerFrame 7
            -- 同じ記号の連続にしない（止まって見えない）
            and (zipWith (/=) frames (drop 1 frames)) `shouldBe` True
    describe "テーマごとの罫線と属性" do
        it "gives each theme its border style, ascii when colour is off" do
            borderStyleFor Phosphor `shouldBe` unicode
            borderStyleFor Amber `shouldBe` unicodeBold
            borderStyleFor Retro `shouldBe` unicodeRounded
            borderStyleFor Monochrome `shouldBe` ascii
        it "defines the retro component attributes in every theme" $
            mapM_
                ( \theme ->
                    mapM_
                        ( \attr ->
                            attrMapLookup attr (attributes theme)
                                `shouldSatisfy` (/= Vty.defAttr)
                        )
                        [badgeAttr, panelAttr, statusBarAttr, progressAttr]
                )
                [minBound .. maxBound]
    describe "動線：ヘルプと j/k" do
        it "accepts ? for help and j/k for movement on the browsing screens" do
            let
                accepted hints = concatMap fst hints
            mapM_
                (\keys -> mapM_ (\b -> accepted keys `shouldContain` [b]) [bind '?', bind 'j', bind 'k'])
                [ keyHints (journalKeys English)
                , keyHints (masterKeys English AccountsTab)
                , keyHints (settingsKeys English)
                ]
        it "shows the help key in the generated footer hints" do
            hintLine (keyHints (journalKeys Japanese))
                `shouldSatisfy` T.isInfixOf "?"
            hintLine (keyHints (masterKeys Japanese AccountsTab))
                `shouldSatisfy` T.isInfixOf "?"
