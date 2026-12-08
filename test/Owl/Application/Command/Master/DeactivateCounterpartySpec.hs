-- | 取引先の無効化と再有効化（FR-MST-004, MS4, AC-096）。
module Owl.Application.Command.Master.DeactivateCounterpartySpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Master.DeactivateCounterparty
import Owl.Application.Command.Master.ReactivateCounterparty
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Application.Port.Master.DeactivateCounterparty
import Owl.Application.Port.Master.ReactivateCounterparty
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference (resolveCounterparty)
import Owl.Application.Port.Transaction.RecordTransaction (RecordTransactionRequest (..))
import Owl.Domain.Book (BookState, bookCounterparties)
import Owl.Domain.Counterparty (Counterparty, findAllCounterparties, findCounterparty, isActive)
import Support.AppFixtures


spec :: Spec
spec = do
    describe "deactivateCounterparty" $ do
        it "AC-096 deactivates the counterparty without deleting it" $ do
            (s, shown) <- withSupplier
            c <-
                expectCommitted (deactivateCounterparty (envOn 3) s (DeactivateCounterpartyRequest shown "取引終了"))
            i <- expectResolved (resolveCounterparty (bookCounterparties s) shown)
            fmap isActive (findCounterparty i (bookCounterparties (committedState c))) `shouldBe` Just False
        it "MS4 a deactivated counterparty is not matched by name, so a new one is registered" $ do
            (s, shown) <- withSupplier
            c <-
                expectCommitted (deactivateCounterparty (envOn 3) s (DeactivateCounterpartyRequest shown "取引終了"))
            r <-
                expectCommitted
                    (recordTransaction (envOn 4) (committedState c) purchase {rtCounterparty = Just "機材商事"})
            length (filter isActive (allParties (committedState r))) `shouldBe` 1
            length (allParties (committedState r)) `shouldBe` 2
        it "rejects deactivating twice through the domain" $ do
            (s, shown) <- withSupplier
            c <-
                expectCommitted (deactivateCounterparty (envOn 3) s (DeactivateCounterpartyRequest shown "取引終了"))
            deactivateCounterparty (envOn 4) (committedState c) (DeactivateCounterpartyRequest shown "再度")
                `shouldSatisfy` isRejected
        it "reports an unknown counterparty and an empty reason at once" $ do
            (s, _) <- withSupplier
            requestErrors (deactivateCounterparty (envOn 3) s (DeactivateCounterpartyRequest "CP-00000000" ""))
                `shouldBe` [UnknownReference "CP-00000000", EmptyReason "reason"]
    describe "reactivateCounterparty" $ do
        it "reactivates a deactivated counterparty" $ do
            (s, shown) <- withSupplier
            c <-
                expectCommitted (deactivateCounterparty (envOn 3) s (DeactivateCounterpartyRequest shown "取引終了"))
            r <-
                expectCommitted
                    (reactivateCounterparty (envOn 4) (committedState c) (ReactivateCounterpartyRequest shown "取引再開"))
            i <- expectResolved (resolveCounterparty (bookCounterparties s) shown)
            fmap isActive (findCounterparty i (bookCounterparties (committedState r))) `shouldBe` Just True
        it "rejects reactivating an active counterparty through the domain" $ do
            (s, shown) <- withSupplier
            reactivateCounterparty (envOn 3) s (ReactivateCounterpartyRequest shown "x")
                `shouldSatisfy` isRejected
    where
        allParties :: BookState -> [Counterparty]
        allParties = findAllCounterparties . bookCounterparties
