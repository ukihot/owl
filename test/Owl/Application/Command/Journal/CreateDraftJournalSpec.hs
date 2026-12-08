-- | 手入力の仕訳下書きの作成（FR-JNL-001, FR-JNL-002）。
module Owl.Application.Command.Journal.CreateDraftJournalSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Journal.CreateDraftJournal
import Owl.Application.Port.Journal.CreateDraftJournal
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (LineRequest (..))
import Owl.Domain.Book
import Owl.Domain.Book.Account (Side (..))
import Support.AppFixtures

import Owl.Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = describe "createDraftJournal" $ do
    it "FR-JNL-001 creates a draft whose origin keeps the reason for manual entry" $ do
        (s, e) <- drafted
        let
            entry = Journal.findEntry e (bookLedger s)
        (Journal.entryStatus <$> entry) `shouldBe` Just Journal.Draft
        (length . Journal.journalLines <$> entry) `shouldBe` Just 2
        (Journal.origin <$> entry) `shouldSatisfy` \case Just (Journal.Manual _) -> True; _ -> False
    it "reports an unknown account, a non-positive amount and an empty reason at once" $ do
        s <- bookCreated
        let
            request =
                draftRequest
                    { cjLines = [LineRequest "9999" Debit 0 Nothing Nothing Nothing Nothing Nothing]
                    , cjReason = ""
                    }
        requestErrors (createDraftJournal (envOn 2) s request)
            `shouldBe` [UnknownAccountCode "9999", NonPositiveAmount 0, EmptyReason "reason"]
    it "rejects a line for an unknown resource before reaching the domain" $ do
        s <- bookCreated
        let
            request =
                draftRequest
                    { cjLines = [LineRequest "1111" Debit 1 Nothing Nothing Nothing (Just "AST-00000000") Nothing]
                    }
        requestErrors (createDraftJournal (envOn 2) s request) `shouldBe` [UnknownReference "AST-00000000"]
    it "rejects an opening entry through the domain (opening balances have their own origin)" $ do
        s <- bookCreated
        createDraftJournal (envOn 2) s draftRequest {cjKind = Journal.Opening} `shouldSatisfy` isRejected
    it "rejects a reversal entry through the domain (J7 reversals only via reverse)" $ do
        s <- bookCreated
        createDraftJournal (envOn 2) s draftRequest {cjKind = Journal.Reversal} `shouldSatisfy` isRejected
