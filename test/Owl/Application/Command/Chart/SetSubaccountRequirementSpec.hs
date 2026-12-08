-- | 補助科目の指定を必須にするかの設定（FR-MST-003, A9, AC-093）。
module Owl.Application.Command.Chart.SetSubaccountRequirementSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Chart.SetSubaccountRequirement
import Owl.Application.Command.Env
import Owl.Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Owl.Application.Port.Chart.SetSubaccountRequirement
import Owl.Application.Port.Journal.CreateDraftJournal (CreateDraftJournalRequest (..))
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (LineRequest (..))
import Owl.Domain.Book (bookChart)
import Owl.Domain.Book.Account
    ( Side (..)
    , SubaccountRequirement (..)
    , findAccountByCode
    , subaccountRequirement
    )
import Support.AppFixtures


spec :: Spec
spec = describe "setSubaccountRequirement" $ do
    it "FR-MST-003 requires a subaccount on the account" $ do
        s <- withBankSubaccount
        c <-
            expectCommitted
                (setSubaccountRequirement (envOn 3) s (SetSubaccountRequirementRequest "1012" True "口座別に管理"))
        fmap subaccountRequirement (findAccountByCode "1012" (bookChart (committedState c)))
            `shouldBe` Just Required
    it "rejects requiring a subaccount on an account without one through the domain" $ do
        s <- bookCreated
        setSubaccountRequirement (envOn 2) s (SetSubaccountRequirementRequest "1012" True "x")
            `shouldSatisfy` isRejected
    it "reports an unknown account and an empty reason at once" $ do
        s <- bookCreated
        requestErrors
            (setSubaccountRequirement (envOn 2) s (SetSubaccountRequirementRequest "9999" True ""))
            `shouldBe` [UnknownAccountCode "9999", EmptyReason "reason"]
    it "AC-093 resolves a line's subaccount by its code within the account" $ do
        s <- withBankSubaccount
        let
            lines' sub =
                [ LineRequest "1012" Debit 100 Nothing Nothing Nothing Nothing sub
                , LineRequest "4001" Credit 100 Nothing Nothing Nothing Nothing Nothing
                ]
        requestErrors (createDraftJournal (envOn 3) s draftRequest {cjLines = lines' (Just "99")})
            `shouldBe` [UnknownSubaccountCode "1012" "99"]
        _ <- expectCommitted (createDraftJournal (envOn 3) s draftRequest {cjLines = lines' (Just "01")})
        pure ()
