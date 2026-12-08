-- | 補助科目のコード・名称の変更（FR-MST-003, MS3）。
module Owl.Application.Command.Chart.ChangeSubaccountSpec (spec) where

import Data.Foldable (toList)
import Test.Hspec

import Owl.Application.Command.Chart.ChangeSubaccount
import Owl.Application.Command.Env
import Owl.Application.Port.Chart.ChangeSubaccount
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book (bookChart)
import Owl.Domain.Book.Account
    ( findAccountByCode
    , subaccountCode
    , subaccountId
    , subaccountName
    , subaccountsOf
    )
import Support.AppFixtures


spec :: Spec
spec = describe "changeSubaccount" $ do
    it "MS3 changes the code and the name while keeping the subaccount id" $ do
        s <- withBankSubaccount
        c <-
            expectCommitted
                (changeSubaccount (envOn 3) s (ChangeSubaccountRequest "1012" "01" "10" "みずほ 本店" "整理"))
        let
            subs st = maybe [] (toList . subaccountsOf) (findAccountByCode "1012" (bookChart st))
        map (\x -> (subaccountCode x, subaccountName x)) (subs (committedState c))
            `shouldBe` [("10", "みずほ 本店")]
        map subaccountId (subs (committedState c)) `shouldBe` map subaccountId (subs s)
    it "reports an unknown subaccount code and an empty reason at once" $ do
        s <- withBankSubaccount
        requestErrors (changeSubaccount (envOn 3) s (ChangeSubaccountRequest "1012" "99" "10" "x" " "))
            `shouldBe` [UnknownSubaccountCode "1012" "99", EmptyReason "reason"]
