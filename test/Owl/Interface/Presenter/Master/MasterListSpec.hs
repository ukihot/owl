-- | プレゼンター：マスタ画面（設計書 11.7、FR-MST-002、FR-MST-006、AC-097）。
module Owl.Interface.Presenter.Master.MasterListSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Data.Text qualified as T

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Master.MasterList (MasterTab (..))
import Owl.Interface.Presenter.Master.MasterList
import Support.AppFixtures (bookCreated)


cellsOf :: MasterRow -> [Text]
cellsOf = \case
    ItemRow _ cells -> cells
    SectionRow _ -> []


spec :: Spec
spec = do
    describe "FR-MST-006 タブ" $ do
        it "shows the four tabs and marks only the chosen one" $ do
            s <- bookCreated
            let
                screen = presentMaster English AccountsTab s
            length (masterTabs screen) `shouldBe` 4
            [i | (i, (_, True)) <- zip [0 :: Int ..] (masterTabs screen)] `shouldBe` [1]
        it "names the tabs in Japanese" $ do
            s <- bookCreated
            map fst (masterTabs (presentMaster Japanese OfficesTab s)) `shouldBe` ["部署", "科目", "取引先", "仕訳辞書"]

    describe "FR-MST-002 科目表：会計要素別・親子・コード順" $ do
        it "heads each element and lists its accounts with their kind" $ do
            s <- bookCreated
            let
                rows = masterRows (presentMaster Japanese AccountsTab s)
            [t | SectionRow t <- rows] `shouldBe` ["資産", "負債", "資本", "収益", "費用"]
            let
                current = [cells | ItemRow _ cells <- rows, any ((== "10") . T.strip) cells]
            case current of
                [cells] -> cells `shouldSatisfy` \cs -> "流動資産" `elem` cs && "集計" `elem` cs
                other -> expectationFailure ("expected one row for 10, got " <> show other)
        it "indents a child under its parent" $ do
            s <- bookCreated
            let
                codes = [c | ItemRow _ (c : _) <- masterRows (presentMaster English AccountsTab s)]
                indent c = T.length (T.takeWhile (== ' ') c)
            case (filter ((== "1") . T.strip) codes, filter ((== "10") . T.strip) codes) of
                ([parent], [child]) -> indent child `shouldSatisfy` (> indent parent)
                other -> expectationFailure ("expected 1 and 10, got " <> show other)

    describe "部署・取引先・仕訳辞書" $ do
        it "marks the primary office" $ do
            s <- bookCreated
            case masterRows (presentMaster English OfficesTab s) of
                [row] -> cellsOf row `shouldSatisfy` elem "primary"
                other -> expectationFailure ("expected one office, got " <> show other)
        it
            "shows an empty state for counterparties of a new book and for journal templates (not yet available)"
            $ do
                s <- bookCreated
                masterEmpty (presentMaster English CounterpartiesTab s) `shouldSatisfy` (/= Nothing)
                let
                    templates = presentMaster English TemplatesTab s
                masterRows templates `shouldBe` []
                masterEmpty templates `shouldSatisfy` (/= Nothing)

    describe "11.7 下部の案内は受け付けるキーから作る" $
        it "shows the tab keys and the key back" $ do
            s <- bookCreated
            masterHelp (presentMaster English AccountsTab s) `shouldSatisfy` \h -> all (`T.isInfixOf` h) ["Tab", "Esc/m"]
