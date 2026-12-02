-- | 単純な取引の一括記録（要件 7.1, UX-018, AC-008〜AC-010）。
module Owl.Application.Command.Transaction.RecordTransactionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Transaction.RecordTransaction
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Application.Port.Transaction.RecordTransaction
import Owl.Domain.Book
import Owl.Domain.Ledger.Journal (EntryStatus (..), Origin (..), entryStatus, findEntry, origin)
import Owl.Domain.Shared.Ref (EntityRef (..))
import Support.AppFixtures

import Owl.Domain.Decision qualified as Decision
import Owl.Domain.Fact qualified as Fact


spec :: Spec
spec = describe "recordTransaction" $ do
    it "records a fact, a decision and a journal entry as distinct, linked records in one transaction" $ do
        s <- bookCreated
        c <- expectCommitted (recordTransaction (envOn 2) s purchase)
        let
            st = committedState c
            r = committedResponse c
        factRef <- expectResolved (resolveFact (bookFacts st) (responseFact r))
        decisionRef <- expectResolved (resolveDecision (bookDecisions st) (responseDecision r))
        entryRef <- expectResolved (resolveEntry (bookLedger st) (responseEntry r))
        Fact.factStatus <$> Fact.findFact factRef (bookFacts st) `shouldBe` Just Fact.Confirmed
        Decision.decisionStatus <$> Decision.findDecision decisionRef (bookDecisions st)
            `shouldBe` Just Decision.Confirmed
        origin <$> findEntry entryRef (bookLedger st) `shouldBe` Just (FromDecisions (decisionRef :| []))
        entryStatus <$> findEntry entryRef (bookLedger st) `shouldBe` Just Posted
    it "keeps the journal as a draft when posting is not requested" $ do
        s <- bookCreated
        c <- expectCommitted (recordTransaction (envOn 2) s purchase {rtPost = False})
        entryRef <-
            expectResolved (resolveEntry (bookLedger (committedState c)) (responseEntry (committedResponse c)))
        entryStatus <$> findEntry entryRef (bookLedger (committedState c)) `shouldBe` Just Draft
    it "the decision's subject is the recorded fact (FR-JNL-008 由来)" $ do
        s <- bookCreated
        c <- expectCommitted (recordTransaction (envOn 2) s purchase)
        let
            st = committedState c
        factRef <- expectResolved (resolveFact (bookFacts st) (responseFact (committedResponse c)))
        decisionRef <-
            expectResolved (resolveDecision (bookDecisions st) (responseDecision (committedResponse c)))
        Decision.inputSubjects . Decision.decisionInput
            <$> Decision.findDecision decisionRef (bookDecisions st)
            `shouldBe` Just (RefFact factRef :| [])
    it "reports every request problem at once and commits nothing" $ do
        s <- bookCreated
        requestErrors
            ( recordTransaction
                (envOn 2)
                s
                purchase {rtDebit = "9998", rtCredit = "9999", rtAmount = 0, rtRecordReason = ""}
            )
            `shouldBe` [ UnknownAccountCode "9998"
                       , UnknownAccountCode "9999"
                       , NonPositiveAmount 0
                       , EmptyReason "recordReason"
                       ]
    it "passes a domain rejection through (a date outside every fiscal year)" $ do
        s <- bookCreated
        recordTransaction (envOn 2) s purchase {rtDate = read "2028-01-05"} `shouldSatisfy` isRejected
    it "rejects posting to an aggregate account through the domain (J4)" $ do
        s <- bookCreated
        recordTransaction (envOn 2) s purchase {rtDebit = "111"} `shouldSatisfy` isRejected
