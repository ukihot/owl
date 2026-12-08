-- | 仕訳下書きの明細の編集（FR-JNL-002, J6）。
module Owl.Application.Command.Journal.EditJournalLineSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Journal.EditJournalLine
import Owl.Application.Port.Journal.EditJournalLine
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (LineRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Book.Account (Side (..))
import Owl.Domain.Shared.Money (Currency (..), Money (..), toMoney)
import Support.AppFixtures

import Owl.Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = describe "editJournalLine" $ do
    it "FR-JNL-002 replaces a line of a draft" $ do
        (s, e) <- drafted
        let
            ref = displayEntryIn (bookLedger s) e <> "/1"
        c <-
            expectCommitted
                ( editJournalLine
                    (envOn 3)
                    s
                    (EditJournalLineRequest ref (LineRequest "5110" Debit 3300 Nothing Nothing Nothing Nothing Nothing))
                )
        ( fmap (toMoney . Journal.lineAmount) . Journal.findLine 1
                =<< Journal.findEntry e (bookLedger (committedState c))
            )
            `shouldBe` Just (Money JPY 3300)
    it "J6 rejects editing a line of a posted entry through the domain" $ do
        sc <- scenario
        editJournalLine
            (envOn 4)
            (scState sc)
            ( EditJournalLineRequest
                (scPurchase sc <> "/1")
                (LineRequest "1111" Debit 1 Nothing Nothing Nothing Nothing Nothing)
            )
            `shouldSatisfy` isRejected
    it "rejects a reference without a line number before reaching the domain" $ do
        (s, e) <- drafted
        let
            ref = displayEntryIn (bookLedger s) e
        requestErrors
            ( editJournalLine
                (envOn 3)
                s
                (EditJournalLineRequest ref (LineRequest "5110" Debit 1 Nothing Nothing Nothing Nothing Nothing))
            )
            `shouldBe` [MalformedReference ref]
