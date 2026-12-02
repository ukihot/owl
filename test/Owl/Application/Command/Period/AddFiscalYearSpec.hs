-- | 会計年度の追加（FR-PRD-001, FR-PRD-004）。
module Owl.Application.Command.Period.AddFiscalYearSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Period.AddFiscalYear
import Owl.Application.Port.Period.AddFiscalYear
import Owl.Domain.Book
import Owl.Domain.Period.FiscalYear (fiscalYears)
import Support.AppFixtures


spec :: Spec
spec = describe "addFiscalYear" $ do
    it "adds the next fiscal year and responds with its id" $ do
        s <- bookCreated
        c <-
            expectCommitted
                (addFiscalYear (envOn 2) s (AddFiscalYearRequest (read "2028-01-01") (read "2028-12-31")))
        responseFiscalYear (committedResponse c) `shouldBe` "FY2028"
        length (fiscalYears (bookYears (committedState c))) `shouldBe` 2
    it "rejects an overlapping year through the domain (FR-PRD-004)" $ do
        s <- bookCreated
        addFiscalYear (envOn 2) s (AddFiscalYearRequest (read "2027-07-01") (read "2028-06-30"))
            `shouldSatisfy` isRejected
