module Owl.Domain.DecisionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec hiding (context)
import Test.QuickCheck (checkCoverage, chooseInteger, cover, forAll)

import Data.Map.Strict qualified as Map

import Owl.Domain.Book.Account (Side (..))
import Owl.Domain.Decision hiding (decisionId)
import Owl.Domain.Shared.Actor (Actor (User))
import Owl.Domain.Shared.Id (PolicyRef (..))
import Owl.Domain.Shared.Ref (EntityRef (..))
import Support.Fixtures
import Support.LedgerFixtures (ctx, decisionId, eid, line)

import Owl.Domain.Fact qualified as F
import Owl.Domain.Ledger.Journal qualified as J
import Owl.Domain.Policy qualified as P


fact :: F.FactId
fact = mkId 611


factContent :: F.FactContent
factContent =
    F.FactContent
        F.Purchase
        (F.FactDates on Nothing Nothing Nothing Nothing)
        "購入"
        Nothing
        (yen 100)
        []
        Nothing
    where
        on = day 2027 2 9


withContext :: (DecisionContext -> Expectation) -> Expectation
withContext verify = case (initialFact, initialPolicy) of
    (Right factEvents, Right policyEvents) ->
        verify
            DecisionContext
                { decisionFacts = foldl' F.applyEvent F.emptyFactState factEvents
                , decisionPolicies = foldl' P.applyEvent P.emptyPolicyState policyEvents
                , otherSubjectExists = const False
                , decisionPostingContext = ctx
                , decisionLedger = J.emptyLedger
                }
    results -> expectationFailure ("fixture commands rejected: " <> show results)
    where
        initialFact =
            F.decide
                (F.FactContext (const False))
                (F.RecordFact fact F.AsConfirmed (F.Manual why) factContent)
                F.emptyFactState
        initialPolicy =
            P.decide
                Nothing
                (P.AdoptPolicyVersion P.defaultPolicyId P.defaultPolicyContent (day 2027 1 1) why)
                P.emptyPolicyState


input :: DecisionInput
input =
    DecisionInput
        { inputSubjects = RefFact fact :| []
        , inputKind = Recognition
        , inputTreatment = P.Expense
        , inputOutcome = Postings (line supplies Debit 100 :| [line payable Credit 100])
        , inputReason = Nothing
        , inputBasisFacts = [("資料", "請求書")]
        , inputEstimates = []
        , inputCalculation = Nothing
        , inputActor = User "owner"
        , inputDecidedOn = day 2027 2 10
        , inputEffectiveOn = day 2027 2 9
        , inputManual = False
        }


noPosting :: DecisionInput
noPosting =
    input
        { inputKind = NonRecognition
        , inputTreatment = P.NoEntry
        , inputOutcome = NoPosting (Just "引渡し時")
        , inputReason = Just why
        }


target :: Maybe JournalTarget
target = Just (JournalTarget (eid 1) J.Regular "仕入" False Nothing)


withEffects
    :: Either [DecisionError] [DecisionEffect] -> ([DecisionEffect] -> Expectation) -> Expectation
withEffects result verify = case result of
    Left errors -> expectationFailure ("command rejected: " <> show errors)
    Right effects -> verify effects


decisionState :: DecisionState -> [DecisionEffect] -> DecisionState
decisionState =
    foldl'
        ( \state effect -> case effect of DecisionChanged event -> applyEvent state event; DecisionJournal _ -> state
        )


spec :: Spec
spec = do
    describe "D3 D4 D7 FR-DEC-001 FR-DEC-007 AC-010" $ do
        it "records proposal and confirmation with a draft and preserves policy, reasons and fact revisions" $
            withContext $ \context ->
                withEffects (decide context (RecordDecision (decisionId 1) input target) emptyDecisionState) $ \effects -> do
                    case effects of
                        [ DecisionChanged (DecisionProposed _)
                            , DecisionChanged (DecisionConfirmed _)
                            , DecisionJournal (J.JournalDrafted entry)
                            ] -> do
                                J.origin entry `shouldBe` J.FromDecisions (decisionId 1 :| [])
                                J.entryStatus entry `shouldBe` J.Draft
                        _ -> expectationFailure ("expected decision and draft events: " <> show effects)
                    let
                        saved = findDecision (decisionId 1) (decisionState emptyDecisionState effects)
                    decisionPolicy <$> saved `shouldBe` Just (Just (PolicyRef P.defaultPolicyId 1))
                    decisionBasedOn <$> saved `shouldBe` Just (Map.singleton fact 1)
                    decisionUsedDefaultReason <$> saved `shouldBe` Just True
                    decisionBasisFacts <$> saved `shouldBe` Just [("資料", "請求書")]
        it "reports unbalanced entries and missing accounts together" $
            withContext $ \context -> do
                let
                    bad = input {inputOutcome = Postings (line (mkId 0) Debit 100 :| [line payable Credit 99])}
                decide context (RecordDecision (decisionId 1) bad target) emptyDecisionState
                    `shouldBe` Left
                        [ DecisionPostingError (J.Unbalanced (yen 100) (yen 99))
                        , DecisionPostingError (J.UnknownAccountOnLine 1 (mkId 0))
                        ]
        it "requires a journal target for postings and rejects an unused target for non-recognition" $
            withContext $ \context -> do
                decide context (RecordDecision (decisionId 1) input Nothing) emptyDecisionState
                    `shouldRejectWith` MissingJournalTarget
                decide context (RecordDecision (decisionId 1) noPosting target) emptyDecisionState
                    `shouldRejectWith` UnexpectedJournalTarget
        it "does not partially confirm when immediate posting is rejected for a closed date" $
            withContext $ \context -> do
                let
                    jan = input {inputEffectiveOn = day 2027 1 20}
                decide
                    context
                    (RecordDecision (decisionId 1) jan (Just (JournalTarget (eid 1) J.Regular "仕入" True Nothing)))
                    emptyDecisionState
                    `shouldSatisfy` (\case Left [DecisionPostingError (J.PeriodClosed _)] -> True; _ -> False)
        it "exercises allowed and rejected postings across the balance boundary" $
            checkCoverage $
                forAll (chooseInteger (99, 100)) $ \credit ->
                    cover 40 (credit == 100) "balanced" $
                        cover 40 (credit /= 100) "unbalanced" $
                            withContext $ \context ->
                                case decide
                                    context
                                    ( RecordDecision
                                        (decisionId 1)
                                        input {inputOutcome = Postings (line supplies Debit 100 :| [line payable Credit credit])}
                                        target
                                    )
                                    emptyDecisionState of
                                    Right [DecisionChanged _, DecisionChanged _, DecisionJournal _] -> credit `shouldBe` 100
                                    Left [DecisionPostingError (J.Unbalanced _ _)] -> credit `shouldBe` 99
                                    result -> expectationFailure ("unexpected posting result: " <> show result)
    describe "D5 D6 D8 FR-POL-006 FR-DEC-004 FR-TRC-006" $ do
        it "requires both manual designation and an explicit reason for unsupported treatment" $
            withContext $ \context -> do
                let
                    unsupported = input {inputTreatment = P.OtherTreatment "特別処理"}
                decide context (RecordDecision (decisionId 1) unsupported target) emptyDecisionState
                    `shouldRejectWith` ManualDecisionRequired
                decide
                    context
                    (RecordDecision (decisionId 1) unsupported {inputManual = True} target)
                    emptyDecisionState
                    `shouldRejectWith` DecisionReasonRequired
                withEffects
                    ( decide
                        context
                        (RecordDecision (decisionId 1) unsupported {inputManual = True, inputReason = Just why} target)
                        emptyDecisionState
                    )
                    $ \effects ->
                        decisionIsManual <$> findDecision (decisionId 1) (decisionState emptyDecisionState effects)
                            `shouldBe` Just True
        it "requires a reason for non-recognition and creates no journal for it" $
            withContext $ \context -> do
                decide
                    context
                    (RecordDecision (decisionId 1) noPosting {inputReason = Nothing} Nothing)
                    emptyDecisionState
                    `shouldRejectWith` DecisionReasonRequired
                withEffects (decide context (RecordDecision (decisionId 1) noPosting Nothing) emptyDecisionState) $ \effects ->
                    effects
                        `shouldSatisfy` ( \case
                                            [DecisionChanged (DecisionProposed _), DecisionChanged (DecisionConfirmed _)] -> True
                                            _ -> False
                                        )
        it "rejects missing targets" $
            withContext $ \context -> do
                let
                    missing = RefFact (mkId 612)
                decide
                    context
                    (ProposeDecision (decisionId 1) input {inputSubjects = RefFact fact :| [missing]})
                    emptyDecisionState
                    `shouldRejectWith` DecisionSubjectUnavailable missing
    describe "D1 D2 F3 F5 FR-EVT-008 FR-DEC-009 FR-DEC-010" $ do
        it "retains original decisions and the supersession reason without modifying journals" $
            withContext $ \context ->
                withEffects (decide context (RecordDecision (decisionId 1) noPosting Nothing) emptyDecisionState) $ \oldEffects -> do
                    let
                        old = decisionState emptyDecisionState oldEffects
                    decide context (WithdrawProposal (decisionId 1) why) old
                        `shouldRejectWith` DecisionNotProposed (decisionId 1)
                    withEffects
                        ( decide
                            context
                            (SupersedeDecision (decisionId 1) (decisionId 2) noPosting (reason "再判断") Nothing)
                            old
                        )
                        $ \effects -> do
                            let
                                state = decisionState old effects
                            decisionStatus <$> findDecision (decisionId 1) state
                                `shouldBe` Just (Superseded (decisionId 2) (reason "再判断"))
                            decisionOutcome <$> findDecision (decisionId 1) state `shouldBe` Just (inputOutcome noPosting)
                            decisionStatus <$> findDecision (decisionId 2) state `shouldBe` Just Confirmed
                            decide context (SupersedeDecision (decisionId 1) (decisionId 3) noPosting why Nothing) state
                                `shouldRejectWith` DecisionNotConfirmed (decisionId 1)
        it "derives staleness after revisions and retractions and prevents confirmation of a stale proposal" $
            withContext $ \context ->
                withEffects (decide context (RecordDecision (decisionId 1) noPosting Nothing) emptyDecisionState) $ \effects -> do
                    let
                        state = decisionState emptyDecisionState effects
                    let
                        facts = decisionFacts context
                    let
                        changed command = foldl' F.applyEvent facts <$> F.decide (F.FactContext (const True)) command facts
                    case (changed (F.ReviseFact fact factContent why), changed (F.RetractFact fact why)) of
                        (Right revised, Right retracted) -> do
                            staleDecisions revised state `shouldBe` [(decisionId 1, FactRevisionChanged fact 1 2)]
                            staleDecisions retracted state `shouldBe` [(decisionId 1, DecisionFactRetracted fact)]
                            withEffects (decide context (ProposeDecision (decisionId 2) noPosting) state) $ \proposal ->
                                decide
                                    context {decisionFacts = revised}
                                    (ConfirmDecision (decisionId 2) Nothing)
                                    (decisionState state proposal)
                                    `shouldRejectWith` DecisionBasisChanged
                        result -> expectationFailure ("fact change rejected: " <> show result)
