-- | プレゼンター：入力欄の候補とマスタの参照（FR-MST-007）。
module Owl.Interface.Presenter.Master.LookupSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Test.Hspec

import Data.Text qualified as T

import Owl.Application.Command.Env (Committed (..))
import Owl.Application.Command.Master.RegisterCounterparty (registerCounterparty)
import Owl.Application.Port.Master.RegisterCounterparty (RegisterCounterpartyRequest (..))
import Owl.Application.Port.Resolve.Input (CounterpartyRequest (..))
import Owl.Application.Port.Resolve.Reference (resolveOffice)
import Owl.Domain.Book (bookOffices)
import Owl.Domain.Counterparty (CounterpartyRole (..))
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Master.Lookup (Lookup (..))
import Owl.Interface.Presenter.Master.Lookup
import Support.AppFixtures (bookCreated, envOn, expectCommitted)


values :: LookupScreen -> [Text]
values = map itemValue . lookupItems


spec :: Spec
spec = do
    describe "FR-MST-007 AC-098 科目の候補" $ do
        it "fills in the code and shows the code and the name" $ do
            s <- bookCreated
            let
                screen = presentLookup Japanese PostableAccounts "101" s
            values screen `shouldBe` ["1011", "1012"]
            map itemCells (lookupItems screen) `shouldSatisfy` any (elem "現金")
            length (lookupHeader screen) `shouldBe` 2
        it "lists every postable account when nothing is typed (to see them all)" $ do
            s <- bookCreated
            length (values (presentLookup English PostableAccounts mempty s)) `shouldSatisfy` (> 30)
        it "says nothing matches instead of showing an empty list" $ do
            s <- bookCreated
            let
                screen = presentLookup English PostableAccounts "999" s
            values screen `shouldBe` []
            lookupEmpty screen `shouldSatisfy` (not . T.null)
        it "offers parents from the summary accounts only" $ do
            s <- bookCreated
            values (presentLookup English SummaryAccounts "1" s)
                `shouldBe` ["1", "10", "101", "102", "103", "11", "111"]

    describe "FR-MST-007 AC-098 取引先・部署の候補" $ do
        it "fills in the counterparty name (the field takes a name)" $ do
            s0 <- bookCreated
            c <-
                expectCommitted
                    ( registerCounterparty
                        (envOn 2)
                        s0
                        (RegisterCounterpartyRequest (CounterpartyRequest "東京商事" (Just "トウキョウ") Nothing (Supplier :| [])))
                    )
            values (presentLookup Japanese Counterparties "トウ" (committedState c)) `shouldBe` ["東京商事"]
        it "fills in an office reference that resolves to the office" $ do
            s <- bookCreated
            case values (presentLookup English Offices mempty s) of
                [ref] -> resolveOffice (bookOffices s) ref `shouldSatisfy` either (const False) (const True)
                other -> expectationFailure ("expected one office, got " <> show other)

    describe "11.7 下部の案内は受け付けるキーから作る" $
        it "shows how to fill in and how to close" $ do
            s <- bookCreated
            lookupHelp (presentLookup English PostableAccounts mempty s) `shouldSatisfy` \h -> all (`T.isInfixOf` h) ["Enter", "Esc"]
