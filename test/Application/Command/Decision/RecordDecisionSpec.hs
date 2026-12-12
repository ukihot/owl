-- | 会計判断の記録（FR-DEC-001, FR-DEC-004）。
module Application.Command.Decision.RecordDecisionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Application.Command.Decision.RecordDecision
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Decision.RecordDecision
import Application.Port.Journal.ReverseJournal (ReverseJournalRequest (..))
import Application.Port.Resolve.Input
    ( AmendsRequest (..)
    , ChangeRequest (..)
    , DecisionRequest (..)
    , JournalRequest (..)
    , LineRequest (..)
    , OutcomeRequest (..)
    )
import Application.Port.Resolve.Reference
import Application.Port.Resolve.Value (resolveAccount)
import Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Decision (DecisionKind (..))
import Domain.Fact (InitialFactStatus (..))
import Domain.Policy (Treatment (..))
import Domain.Shared.Change (ChangeCategory (..))
import Support.AppFixtures

import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal


notRecognized :: Text -> DecisionRequest
notRecognized fact =
    (capitalize fact) {
        drKind = NonRecognition
        , drTreatment = NoEntry
        , drOutcome = NoPostingBecause (Just "見積りのみで取引は未成立")
        , drReason = Just "契約前のため認識しない"
        }


spec :: Spec
spec = describe "recordDecision" $ do
    it "FR-DEC-004 proposes and confirms at once, leaving the entry as a draft when not posting" $ do
        (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
        c <-
            expectCommitted
                ( recordDecision
                    (envOn 3)
                    s
                    ( RecordDecisionRequest
                        (capitalize (displayFactIn (bookFacts s) fact))
                        (Just (JournalRequest "機材の購入" False))
                    )
                )
        let
            later = committedState c
        d <-
            expectResolved
                (resolveDecision (bookDecisions later) (responseRecordedDecision (committedResponse c)))
        entryRef <-
            maybe (fail "expected a journal entry") pure (responseRecordedEntry (committedResponse c))
        e <- expectResolved (resolveEntry (bookLedger later) entryRef)
        (Decision.decisionStatus <$> Decision.findDecision d (bookDecisions later))
            `shouldBe` Just Decision.Confirmed
        (Journal.entryStatus <$> Journal.findEntry e (bookLedger later)) `shouldBe` Just Journal.Draft
    it "FR-DEC-002 records a non-recognition decision without a journal entry" $ do
        (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
        c <-
            expectCommitted
                ( recordDecision
                    (envOn 3)
                    s
                    (RecordDecisionRequest (notRecognized (displayFactIn (bookFacts s) fact)) Nothing)
                )
        responseRecordedEntry (committedResponse c) `shouldBe` Nothing
    it "rejects a non-recognition decision without a reason through the domain" $ do
        (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
        let
            request = (notRecognized (displayFactIn (bookFacts s) fact)) {drReason = Nothing}
        recordDecision (envOn 3) s (RecordDecisionRequest request Nothing) `shouldSatisfy` isRejected
    it "rejects a journal for a decision without postings through the domain" $ do
        (s, fact) <- recordedFact 2 AsConfirmed =<< bookCreated
        recordDecision
            (envOn 3)
            s
            ( RecordDecisionRequest
                (notRecognized (displayFactIn (bookFacts s) fact))
                (Just (JournalRequest "x" False))
            )
            `shouldSatisfy` isRejected
    it
        "AC-066 AC-067 AC-068 FR-COR-011 FR-COR-012 adjusts and corrects a posted entry through decisions"
        $ do
            s <- bookCreated
            p <- expectCommitted (recordTransaction (envOn 2) s purchase)
            original <-
                expectResolved (resolveEntry (bookLedger (committedState p)) (responseEntry (committedResponse p)))
            let
                response = committedResponse p
                amend state how debit credit amount =
                    (capitalize (responseFact response)) {
                        drOutcome =
                            AmendLines
                                (how (displayEntryIn (bookLedger state) original))
                                ( LineRequest debit Debit amount Nothing Nothing Nothing Nothing Nothing
                                    :| [LineRequest credit Credit amount Nothing Nothing Nothing Nothing Nothing]
                                )
                        , drEffectiveOn = fromGregorian 2027 2 20
                        , drChange = Just ChangeNone
                        , drPeriodEffects = []
                        , drImpracticable = Nothing
                        }
                record env state request =
                    recordDecision env state (RecordDecisionRequest request (Just (JournalRequest "取得原価の訂正" True)))
            record
                (envOn 3)
                (committedState p)
                (amend (committedState p) AdjustEntry "2012" "1111" 10000) {drChange = Nothing}
                `shouldBe` Left (Rejected [BookDecisionError Decision.ChangeCategoryRequired])
            adjusted <-
                expectCommitted
                    (record (envOn 3) (committedState p) (amend (committedState p) AdjustEntry "2012" "1111" 10000))
            reverseJournal
                (envOn 4)
                (committedState adjusted)
                ( ReverseJournalRequest
                    (displayEntryIn (bookLedger (committedState adjusted)) original)
                    (fromGregorian 2027 2 21)
                    "取消"
                    False
                )
                `shouldSatisfy` \case
                    Left (Rejected [BookJournalError (Journal.HasActiveAdjustments e [_])]) -> e == original
                    _ -> False
            corrected <-
                expectCommitted
                    ( record
                        (envOn 4)
                        (committedState adjusted)
                        (amend (committedState adjusted) CorrectEntry "1111" "2012" 80000)
                    )
            let
                ledger = bookLedger (committedState corrected)
            new <-
                maybe
                    (fail "expected a correcting entry")
                    (expectResolved . resolveEntry ledger)
                    (responseRecordedEntry (committedResponse corrected))
            Journal.correctedBy original ledger `shouldBe` Just new
            Journal.activeAdjustments original ledger `shouldBe` []
            equipment <- expectResolved (resolveAccount (bookChart (committedState corrected)) "1111")
            Map.lookup equipment (Journal.deriveNetByAccount ledger) `shouldBe` Just 80000
            record
                (envOn 5)
                (committedState corrected)
                (amend (committedState corrected) CorrectEntry "1111" "2012" 70000)
                `shouldSatisfy` \case
                    Left (Rejected [BookDecisionError (Decision.DecisionPostingError (Journal.AlreadyReversed e _))]) -> e == original
                    _ -> False
            d <-
                expectResolved
                    ( resolveDecision
                        (bookDecisions (committedState corrected))
                        (responseRecordedDecision (committedResponse corrected))
                    )
            (Decision.decisionChange <$> Decision.findDecision d (bookDecisions (committedState corrected)))
                `shouldBe` Just (Just NotAnAccountingChange)
