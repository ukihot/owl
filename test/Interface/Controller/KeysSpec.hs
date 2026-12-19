-- | 画面ごとのキー操作（設計書 11.7、FR-MST-006）：振り分けと下部の案内が同じ一覧から作られ、衝突がない。
module Interface.Controller.KeysSpec (spec) where

import Brick.Keybindings (Binding, bind, ctrl)
import Data.Functor.Identity (Identity (..))
import Test.Hspec

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Interface.Catalog.Keys
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Keys
import Interface.Controller.Master.MasterList


-- | 画面の振り分けが作れ、案内にはキーのある操作がすべて出る（キーのない操作は出さない）。
wellFormed :: (Bounded k, Enum k, Ord k, Show k) => ScreenKeys k -> Expectation
wellFormed keys = do
    either (Left . map fst) (const (Right ())) (screenDispatcher keys (const (Identity ())))
        `shouldBe` Right ()
    map snd (keyHints keys)
        `shouldBe` [describeKey keys k | k <- everyAction, not (null (keysOf keys k))]
    concatMap fst (keyHints keys) `shouldMatchList` concatMap (keysOf keys) everyAction


accepts :: (Bounded k, Enum k, Ord k, Show k) => ScreenKeys k -> Binding -> Bool
accepts keys b = b `elem` concatMap fst (keyHints keys)


spec :: Spec
spec = do
    describe "11.7 AC-097 キーの振り分けと案内は同じ一覧から作り、衝突がない" $
        mapM_
            ( \lang -> it ("in " <> show lang) $ do
                wellFormed (journalKeys lang)
                wellFormed (settingsKeys lang)
                mapM_ (wellFormed . masterKeys lang) [minBound .. maxBound]
                mapM_ (wellFormed . formKeys lang) [False, True]
                wellFormed (lookupKeys lang)
                wellFormed (exploreKeys lang)
            )
            [minBound .. maxBound]

    describe "FR-MST-006 m はマスタ画面を開く共通キー（文字を入力する画面を除く）" $ do
        it "is accepted and shown on the journal, settings and master screens" $ do
            accepts (journalKeys English) (bind 'm') `shouldBe` True
            accepts (settingsKeys English) (bind 'm') `shouldBe` True
            all (\tab -> accepts (masterKeys English tab) (bind 'm')) [minBound .. maxBound] `shouldBe` True
        it "is left to the input fields on a form" $
            any (\l -> accepts (formKeys English l) (bind 'm')) [False, True] `shouldBe` False
        it "shows the keys in the hint line" $
            hintLine (keyHints (journalKeys Japanese)) `shouldSatisfy` \line -> all (`elem` T.words line) ["m", "↑/k", "↓/j", "?", "q/Esc"]

    describe "マスタ画面のタブ" $ do
        it "switches tabs with Tab and Shift+Tab, wrapping at the ends" $ do
            accepts (masterKeys English AccountsTab) (bind '\t') `shouldBe` True
            accepts (masterKeys English AccountsTab) (bind Vty.KBackTab) `shouldBe` True
            nextTab maxBound `shouldBe` minBound
            previousTab minBound `shouldBe` (maxBound :: MasterTab)
            map nextTab [OfficesTab, AccountsTab, CounterpartiesTab]
                `shouldBe` [AccountsTab, CounterpartiesTab, TemplatesTab]
        it "stops the selection at both ends" $ do
            moveSelection 3 1 2 `shouldBe` 2
            moveSelection 3 (-1) 0 `shouldBe` 0
            moveSelection 0 1 0 `shouldBe` 0

    describe "FR-MST-008 マスタの編集はタブごとに使える操作だけを受け付け、案内する" $ do
        let
            offered tab = [c | c <- "nedpvboa", accepts (masterKeys English tab) (bind c)]
        it "offers add, change and close on offices, with making the primary office" $
            offered OfficesTab `shouldBe` "nedp"
        it "offers moving accounts and adding sub-accounts and the requirement on accounts" $
            offered AccountsTab `shouldBe` "nedvbo"
        it "offers add, change and stop/resume on counterparties" $
            offered CounterpartiesTab `shouldBe` "ned"
        it "FR-MST-005 offers add, change, stop/resume and expand-to-draft on journal templates" $
            offered TemplatesTab `shouldBe` "neda"

    describe "FR-MST-007 候補とマスタの参照は、マスタを受ける欄だけで受け付ける" $ do
        it "accepts ↓ and Ctrl+Space on a field that takes a master item" $ do
            accepts (formKeys English True) (bind Vty.KDown) `shouldBe` True
            accepts (formKeys English True) (ctrl ' ') `shouldBe` True
        it "neither accepts nor shows them on other fields" $ do
            accepts (formKeys English False) (bind Vty.KDown) `shouldBe` False
            accepts (formKeys English False) (ctrl ' ') `shouldBe` False
        it "names Ctrl+Space once in the hint line" $
            T.count "Ctrl+Space" (hintLine (keyHints (formKeys English True))) `shouldBe` 1
        it "accepts Tab and Shift+Tab while picking, to fill in and move between fields" $ do
            accepts (lookupKeys English) (bind '\t') `shouldBe` True
            accepts (lookupKeys English) (bind Vty.KBackTab) `shouldBe` True
