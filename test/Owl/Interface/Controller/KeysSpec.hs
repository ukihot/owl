-- | 画面ごとのキー操作（設計書 11.7、FR-MST-006）：振り分けと下部の案内が同じ一覧から作られ、衝突がない。
module Owl.Interface.Controller.KeysSpec (spec) where

import Brick.Keybindings (Binding, bind)
import Data.Functor.Identity (Identity (..))
import Test.Hspec

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Owl.Interface.Catalog.Keys
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Keys
import Owl.Interface.Controller.Master.MasterList


-- | 画面の振り分けが作れ、案内に全ての操作のキーが出る。
wellFormed :: (Bounded k, Enum k, Ord k, Show k) => ScreenKeys k -> Expectation
wellFormed keys = do
    either (Left . map fst) (const (Right ())) (screenDispatcher keys (const (Identity ())))
        `shouldBe` Right ()
    map snd (keyHints keys) `shouldBe` map (describeKey keys) everyAction
    concatMap fst (keyHints keys) `shouldMatchList` concatMap (keysOf keys) everyAction


accepts :: (Bounded k, Enum k, Ord k, Show k) => ScreenKeys k -> Binding -> Bool
accepts keys b = b `elem` concatMap fst (keyHints keys)


spec :: Spec
spec = do
    describe "11.7 キーの振り分けと案内は同じ一覧から作り、衝突がない" $
        mapM_
            ( \lang -> it ("in " <> show lang) $ do
                wellFormed (journalKeys lang)
                wellFormed (settingsKeys lang)
                wellFormed (masterKeys lang)
                wellFormed (formKeys lang)
            )
            [minBound .. maxBound]

    describe "FR-MST-006 m はマスタ画面を開く共通キー（文字を入力する画面を除く）" $ do
        it "is accepted and shown on the journal, settings and master screens" $ do
            accepts (journalKeys English) (bind 'm') `shouldBe` True
            accepts (settingsKeys English) (bind 'm') `shouldBe` True
            accepts (masterKeys English) (bind 'm') `shouldBe` True
        it "is left to the input fields on a form" $
            accepts (formKeys English) (bind 'm') `shouldBe` False
        it "shows the keys in the hint line" $
            hintLine (keyHints (journalKeys Japanese)) `shouldSatisfy` \line -> all (`elem` T.words line) ["m", "↑", "q/Esc"]

    describe "マスタ画面のタブ" $ do
        it "switches tabs with Tab and Shift+Tab, wrapping at the ends" $ do
            accepts (masterKeys English) (bind '\t') `shouldBe` True
            accepts (masterKeys English) (bind Vty.KBackTab) `shouldBe` True
            nextTab maxBound `shouldBe` minBound
            previousTab minBound `shouldBe` (maxBound :: MasterTab)
            map nextTab [OfficesTab, AccountsTab, CounterpartiesTab]
                `shouldBe` [AccountsTab, CounterpartiesTab, TemplatesTab]
        it "stops the selection at both ends" $ do
            moveSelection 3 1 2 `shouldBe` 2
            moveSelection 3 (-1) 0 `shouldBe` 0
            moveSelection 0 1 0 `shouldBe` 0
