-- | 読み取りモデル：マスタの一覧（科目表・部署・取引先。11.7、FR-MST-002、FR-MST-006）。
module Owl.Query.MasterViewSpec (spec) where

import Data.List (sort)
import Test.Hspec

import Owl.Domain.Book (bookChart, bookCounterparties, bookOffices)
import Owl.Domain.Book.Account (AccountType (..), code, findAllAccounts)
import Owl.Query.MasterView
import Support.AppFixtures (bookCreated)


codesOf :: ChartSection -> [ChartRow]
codesOf = sectionRows


spec :: Spec
spec = do
    describe "FR-MST-002 FR-MST-006 chartView：会計要素別・親子・コード順" $ do
        it "has one section per element in the order asset, liability, equity, income, expense" $ do
            s <- bookCreated
            map sectionElement (chartView (bookChart s)) `shouldBe` [Asset, Liability, Equity, Income, Expense]
        it "lists each account under its parent, deeper by one level, in code order" $ do
            s <- bookCreated
            case chartView (bookChart s) of
                assets : _ -> do
                    let
                        rows = [(chartCode r, chartDepth r) | r <- codesOf assets]
                    take 5 rows `shouldBe` [("1", 0), ("10", 1), ("101", 2), ("1011", 3), ("1012", 3)]
                    -- 親子の順でも、同じ親の子はコード順
                    let
                        level2 = [c | (c, 2) <- rows]
                    level2 `shouldBe` sort level2
                [] -> expectationFailure "no sections"
        it "marks summary accounts and postable accounts (A3)" $ do
            s <- bookCreated
            let
                kinds = [(chartCode r, chartKind r) | sec <- chartView (bookChart s), r <- sectionRows sec]
            lookup "10" kinds `shouldBe` Just SummaryAccount
            lookup "1011" kinds `shouldSatisfy` \case
                Just (PostableAccount _) -> True
                _ -> False
        it "lists every account of the chart exactly once" $ do
            s <- bookCreated
            let
                codes = [chartCode r | sec <- chartView (bookChart s), r <- sectionRows sec]
            sort codes `shouldBe` sort (map code (findAllAccounts (bookChart s)))

    describe "officeView・counterpartyView" $ do
        it "lists the first office as the open primary office" $ do
            s <- bookCreated
            case officeView (bookOffices s) of
                [office] -> do
                    officePrimary office `shouldBe` True
                    officeClosedOn office `shouldBe` Nothing
                other -> expectationFailure ("expected one office, got " <> show other)
        it "has no counterparties in a new book" $ do
            s <- bookCreated
            counterpartyView (bookCounterparties s) `shouldBe` []
