-- | 補助科目の追加（FR-MST-003, A8）。
module Owl.Application.Command.Chart.AddSubaccountSpec (spec) where

import Data.Foldable (toList)
import Test.Hspec

import Owl.Application.Command.Chart.AddSubaccount
import Owl.Application.Port.Chart.AddSubaccount
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book (bookChart)
import Owl.Domain.Book.Account (findAccountByCode, subaccountCode, subaccountName, subaccountsOf)
import Support.AppFixtures


spec :: Spec
spec = describe "addSubaccount" $ do
    it "FR-MST-003 adds a subaccount under the account with the code and the name" $ do
        s <- withBankSubaccount
        fmap
            (map (\x -> (subaccountCode x, subaccountName x)) . toList . subaccountsOf)
            (findAccountByCode "1012" (bookChart s))
            `shouldBe` Just [("01", "みずほ銀行")]
    it "A8 rejects a code already used under the same account through the domain" $ do
        s <- withBankSubaccount
        addSubaccount (envOn 3) s (AddSubaccountRequest "1012" "01" "三井住友銀行") `shouldSatisfy` isRejected
    it "reports an unknown account code" $ do
        s <- bookCreated
        requestErrors (addSubaccount (envOn 2) s (AddSubaccountRequest "9999" "01" "x"))
            `shouldBe` [UnknownAccountCode "9999"]
