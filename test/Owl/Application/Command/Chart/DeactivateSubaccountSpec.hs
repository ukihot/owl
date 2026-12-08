-- | 補助科目の無効化と再有効化（FR-MST-003, MS4）。
module Owl.Application.Command.Chart.DeactivateSubaccountSpec (spec) where

import Data.Foldable (toList)
import Test.Hspec

import Owl.Application.Command.Chart.DeactivateSubaccount
import Owl.Application.Command.Chart.ReactivateSubaccount
import Owl.Application.Command.Env
import Owl.Application.Port.Chart.DeactivateSubaccount
import Owl.Application.Port.Chart.ReactivateSubaccount
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book (BookState, bookChart)
import Owl.Domain.Book.Account
    ( AccountStatus (..)
    , findAccountByCode
    , subaccountStatus
    , subaccountsOf
    )
import Support.AppFixtures


statuses :: BookState -> [Bool]
statuses st =
    maybe
        []
        (map ((== Active) . subaccountStatus) . toList . subaccountsOf)
        (findAccountByCode "1012" (bookChart st))


spec :: Spec
spec = do
    describe "deactivateSubaccount" $ do
        it "MS4 keeps the subaccount as inactive instead of deleting it" $ do
            s <- withBankSubaccount
            c <-
                expectCommitted (deactivateSubaccount (envOn 3) s (DeactivateSubaccountRequest "1012" "01" "解約"))
            statuses (committedState c) `shouldBe` [False]
        it "reports an unknown account and an empty reason at once" $ do
            s <- withBankSubaccount
            requestErrors (deactivateSubaccount (envOn 3) s (DeactivateSubaccountRequest "9999" "01" ""))
                `shouldBe` [UnknownAccountCode "9999", EmptyReason "reason"]
    describe "reactivateSubaccount" $ do
        it "reactivates an inactive subaccount" $ do
            s <- withBankSubaccount
            c <-
                expectCommitted (deactivateSubaccount (envOn 3) s (DeactivateSubaccountRequest "1012" "01" "解約"))
            d <-
                expectCommitted
                    (reactivateSubaccount (envOn 4) (committedState c) (ReactivateSubaccountRequest "1012" "01" "再開"))
            statuses (committedState d) `shouldBe` [True]
        it "rejects an active subaccount through the domain" $ do
            s <- withBankSubaccount
            reactivateSubaccount (envOn 3) s (ReactivateSubaccountRequest "1012" "01" "再開")
                `shouldSatisfy` isRejected
