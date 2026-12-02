-- | 帳簿の作成（UC-001, FR-BOOK-001）。
module Owl.Application.Command.Book.CreateBookSpec (spec) where

import Test.Hspec

import Data.List.NonEmpty qualified as NE

import Owl.Application.Command.Book.CreateBook
import Owl.Application.Command.Env
import Owl.Application.Command.Error (AppError (..))
import Owl.Application.Port.Book.CreateBook
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Domain.Book hiding (createBook)
import Owl.Domain.Book.Account (findAllAccounts)
import Owl.Domain.Event (DomainEvent (..))
import Owl.Domain.Period.FiscalYear (PeriodError (..))
import Support.AppFixtures


spec :: Spec
spec = describe "createBook" $ do
    it "creates the book, its fiscal year, the standard chart and the default policy in one transaction" $ do
        c <- expectCommitted (createBook (envOn 1) emptyBookState createRequest)
        fmap (const ()) (bookIdentity (committedState c)) `shouldBe` Just ()
        length (findAllAccounts (bookChart (committedState c))) `shouldBe` 65
        txParent (committedTx c) `shouldBe` Nothing
        NE.head (committedEvents c) `shouldSatisfy` \case BookEvent _ -> True; _ -> False
    it "responds with the book's display id" $ do
        c <- expectCommitted (createBook (envOn 1) emptyBookState createRequest)
        responseBook (committedResponse c) `shouldSatisfy` (/= "")
    it "rejects creating a second book in the same state" $ do
        s <- bookCreated
        createBook (envOn 2) s createRequest `shouldSatisfy` isRejected
    it "rejects an unsupported currency before reaching the domain (DR-003)" $
        requestErrors (createBook (envOn 1) emptyBookState createRequest {cbCurrency = "USD"})
            `shouldBe` [UnsupportedCurrencyCode "USD"]
    it "passes the domain's rejection through (end before start)" $
        createBook (envOn 1) emptyBookState createRequest {cbYearEnd = cbYearStart createRequest}
            `shouldSatisfy` \case
                Left (Rejected es) -> BookPeriodError EndNotMonthEnd `elem` es
                _ -> False
