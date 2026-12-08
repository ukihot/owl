module Owl.Domain.DecisionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec hiding (context)
import Test.QuickCheck (checkCoverage, chooseInteger, cover, forAll, ioProperty, oneof)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Owl.Domain.Book.Account (AccountId, Side (..))
import Owl.Domain.Counterparty (emptyCounterparties)
import Owl.Domain.Decision hiding (decisionId)
import Owl.Domain.Shared.Actor (Actor (User))
import Owl.Domain.Shared.Change (ChangeCategory (..))
import Owl.Domain.Shared.Id (PolicyRef (..))
import Owl.Domain.Shared.Ref (EntityRef (..))
import Support.Fixtures
import Support.LedgerFixtures (ctx, decisionId, eid, given, line, posted, purchase)

import Owl.Domain.Fact qualified as F
import Owl.Domain.Ledger.Journal qualified as J
import Owl.Domain.Period.FiscalYear qualified as Y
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
                , isConfirmedErrorAssessment = const False
                , decisionYears = years
                }
    results -> expectationFailure ("fixture commands rejected: " <> show results)
    where
        initialFact =
            F.decide
                (F.FactContext (const False) emptyCounterparties)
                ( F.RecordFact
                    (F.KnowledgeInput (day 2027 4 12) Nothing)
                    fact
                    F.AsConfirmed
                    (F.Manual why)
                    factContent
                )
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
        , inputOutcome = Postings (line supplies Debit 100 :| [line payable Credit 100]) Nothing
        , inputReason = Nothing
        , inputBasisFacts = [("資料", "請求書")]
        , inputEstimates = []
        , inputCalculation = Nothing
        , inputActor = User "owner"
        , inputDecidedOn = day 2027 2 10
        , inputEffectiveOn = day 2027 2 9
        , inputManual = False
        , inputChange = Nothing
        , inputPeriodEffects = []
        , inputImpracticable = Nothing
        }


-- | 2025〜2027 年度。
years :: Y.FiscalYearState
years = foldl' add Y.emptyYears [(day y 1 1, day y 12 31) | y <- [2025, 2026, 2027]]
    where
        add state (from, to) = either (error . show) (Y.applyEvent state) (Y.decide (Y.AddFiscalYear from to) state)


fy :: Integer -> Y.FiscalYearId
fy n = case [Y.fiscalYearId y | y <- Y.fiscalYears years, Y.yearStart y == day n 1 1] of
    i : _ -> i
    [] -> Y.FiscalYearId ("missing " <> T.show n)


effect :: Integer -> AccountId -> Integer -> PeriodEffect
effect year account amount = PeriodEffect (fy year) account (yen amount) Nothing


{- | 2026 年度の消耗品費と未払金の計上漏れ 100 を、2027 年度に過年度修正（資本）で訂正する。
期間別影響額は 2026 年度に消耗品費 +100（借方）・未払金 -100（貸方）。
-}
restatement :: DecisionInput
restatement =
    input
        { inputOutcome = Postings (line ownerDraw Debit 100 :| [line payable Credit 100]) Nothing
        , inputReason = Just why
        , inputManual = True
        , inputChange = Just (ErrorCorrection (mkId 31 :| []))
        , inputPeriodEffects = [effect 2026 supplies 100, effect 2026 payable (-100)]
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
target = Just (JournalTarget (eid 1) J.Regular "仕入" False Nothing [])


withEffects
    :: Either [DecisionError] [DecisionEffect] -> ([DecisionEffect] -> Expectation) -> Expectation
withEffects result verify = case result of
    Left errors -> expectationFailure ("command rejected: " <> show errors)
    Right effects -> verify effects


decisionState :: DecisionState -> [DecisionEffect] -> DecisionState
decisionState =
    foldl'
        ( \state change -> case change of DecisionChanged event -> applyEvent state event; DecisionJournal _ -> state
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
                    bad = input {inputOutcome = Postings (line (mkId 0) Debit 100 :| [line payable Credit 99]) Nothing}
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
                    (RecordDecision (decisionId 1) jan (Just (JournalTarget (eid 1) J.Regular "仕入" True Nothing [])))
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
                                        input {inputOutcome = Postings (line supplies Debit 100 :| [line payable Credit credit]) Nothing}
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
                            ( SupersedeDecision
                                (decisionId 1)
                                (decisionId 2)
                                noPosting {inputChange = Just NotAnAccountingChange}
                                (reason "再判断")
                                Nothing
                            )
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
                        changed command =
                            foldl' F.applyEvent facts
                                <$> F.decide (F.FactContext (const True) emptyCounterparties) command facts
                    case ( changed
                            (F.ReviseFact (F.KnowledgeInput (day 2027 4 12) Nothing) fact F.CorrectsRecord factContent why)
                         , changed (F.RetractFact (F.KnowledgeInput (day 2027 4 12) Nothing) fact why)
                         ) of
                        (Right revised, Right retracted) -> do
                            staleDecisions revised (const True) state `shouldBe` [(decisionId 1, FactRevisionChanged fact 1 2)]
                            staleDecisions retracted (const True) state `shouldBe` [(decisionId 1, DecisionFactRetracted fact)]
                            withEffects (decide context (ProposeDecision (decisionId 2) noPosting) state) $ \proposal ->
                                decide
                                    context {decisionFacts = revised}
                                    (ConfirmDecision (decisionId 2) Nothing)
                                    (decisionState state proposal)
                                    `shouldRejectWith` DecisionBasisChanged
                        result -> expectationFailure ("fact change rejected: " <> show result)
    describe "C1〜C6 FR-CHG-001 AC-068 会計上の変更区分" $ do
        let
            record context i x = decide context (RecordDecision (decisionId i) x Nothing) emptyDecisionState
            supersede context x old = decide context (SupersedeDecision (decisionId 1) (decisionId 2) x (reason "再判断") Nothing) old
            withRecorded context x verify = withEffects (record context 1 x) (verify . decisionState emptyDecisionState)
        it "C1 requires a change category to supersede and records it on the new decision" $
            withContext $ \context ->
                withRecorded context noPosting $ \old -> do
                    supersede context noPosting old `shouldRejectWith` ChangeCategoryRequired
                    withEffects (supersede context noPosting {inputChange = Just NotAnAccountingChange} old) $ \effects ->
                        (decisionChange <$> findDecision (decisionId 2) (decisionState old effects))
                            `shouldBe` Just (Just NotAnAccountingChange)
        it "C6 keeps a decision without a change category as entered" $
            withContext $ \context ->
                withRecorded context noPosting $ \state ->
                    (decisionChange <$> findDecision (decisionId 1) state) `shouldBe` Just Nothing
        it "C3 accepts only confirmed error assessments for an error correction" $
            withContext $ \context0 -> do
                let
                    context = context0 {isConfirmedErrorAssessment = (== mkId 31)}
                    correcting ids = noPosting {inputChange = Just (ErrorCorrection ids)}
                record context 1 (correcting (mkId 32 :| [mkId 31]))
                    `shouldRejectWith` ErrorAssessmentUnavailable (mkId 32)
                record context 1 (correcting (mkId 31 :| [])) `shouldSatisfy` either (const False) (const True)
        it "C4 requires the policy change to name the version applied to the decision" $
            withContext $ \context -> do
                let
                    other = PolicyRef P.defaultPolicyId 2
                    applied = PolicyRef P.defaultPolicyId 1
                record context 1 noPosting {inputChange = Just (PolicyChange other)}
                    `shouldRejectWith` PolicyChangeMismatch other (Just applied)
                record context 1 noPosting {inputChange = Just (PolicyChange applied)}
                    `shouldSatisfy` either (const False) (const True)
        it "C5 accepts an estimate change only when the old decision is an estimate or a measurement" $
            withContext $ \context -> do
                let
                    estimate = noPosting {inputChange = Just EstimateChange}
                withRecorded context noPosting $ \old ->
                    supersede context estimate old `shouldRejectWith` EstimateChangeOnKind NonRecognition
                withRecorded context noPosting {inputKind = Measurement} $ \old ->
                    supersede context estimate old `shouldSatisfy` either (const False) (const True)
                withRecorded context noPosting {inputKind = Estimate} $ \old ->
                    supersede context estimate old `shouldSatisfy` either (const False) (const True)
    describe "K10 C2 FR-COR-011 訂正・差額修正は判断から生成する" $ do
        let
            original = eid 9
            ledger = given (posted original purchase)
            onLedger context = context {decisionLedger = ledger}
            lines900k = line equipment Debit 900000 :| [line payable Credit 900000]
            amend how =
                input
                    { inputEffectiveOn = day 2027 2 20
                    , inputOutcome = Postings lines900k (Just (how original))
                    , inputChange = Just NotAnAccountingChange
                    , inputReason = Just why
                    }
            posting = JournalTarget (eid 1) J.Regular "訂正" True Nothing []
        it "C2 requires a change category for an amending decision" $
            withContext $ \context ->
                decide
                    (onLedger context)
                    (RecordDecision (decisionId 1) (amend AmendsByAdjustment) {inputChange = Nothing} (Just posting))
                    emptyDecisionState
                    `shouldRejectWith` ChangeCategoryRequired
        it "creates and posts an adjustment from the decision" $
            withContext $ \context ->
                withEffects
                    ( decide
                        (onLedger context)
                        (RecordDecision (decisionId 1) (amend AmendsByAdjustment) (Just posting))
                        emptyDecisionState
                    )
                    $ \effects ->
                        [J.origin e | DecisionJournal (J.JournalDrafted e) <- effects]
                            `shouldBe` [J.AdjustmentOf original (decisionId 1 :| [])]
        it "corrects the whole group from the decision with the reversal ids it was given" $
            withContext $ \context -> do
                decide
                    (onLedger context)
                    (RecordDecision (decisionId 1) (amend AmendsByCorrection) (Just posting))
                    emptyDecisionState
                    `shouldRejectWith` DecisionPostingError (J.CorrectionGroupMismatch [original])
                withEffects
                    ( decide
                        (onLedger context)
                        (RecordDecision (decisionId 1) (amend AmendsByCorrection) (Just posting {targetReversals = [eid 2]}))
                        emptyDecisionState
                    )
                    $ \effects ->
                        [J.origin e | DecisionJournal (J.JournalDrafted e) <- effects]
                            `shouldBe` [J.ReversalOf original why, J.CorrectionOf original why (decisionId 1 :| [])]
        it "requires an amending decision to post immediately" $
            withContext $ \context ->
                decide
                    (onLedger context)
                    (RecordDecision (decisionId 1) (amend AmendsByAdjustment) (Just posting {targetPost = False}))
                    emptyDecisionState
                    `shouldRejectWith` AmendmentRequiresPosting
    describe "6.17.4 CHK-DEC-02 誤謬の評価の改訂" $
        it "derives staleness when an error assessment it corrects is no longer a confirmed error" $
            withContext $ \context0 -> do
                let
                    context = context0 {isConfirmedErrorAssessment = const True}
                    correcting = noPosting {inputChange = Just (ErrorCorrection (mkId 31 :| []))}
                withEffects (decide context (RecordDecision (decisionId 1) correcting Nothing) emptyDecisionState) $ \effects -> do
                    let
                        state = decisionState emptyDecisionState effects
                    staleDecisions (decisionFacts context) (const True) state `shouldBe` []
                    staleDecisions (decisionFacts context) (const False) state
                        `shouldBe` [(decisionId 1, ErrorAssessmentNotCurrent (mkId 31))]
    describe "RS1〜RS3 FR-CHG-005 期間別影響額" $ do
        let
            proposeWith context changes =
                decide
                    context {isConfirmedErrorAssessment = const True}
                    (ProposeDecision (decisionId 1) (changes restatement))
                    emptyDecisionState
            amounts =
                oneof
                    [ (\n -> (n, n)) <$> chooseInteger (1, 300)
                    , (,) <$> chooseInteger (1, 300) <*> chooseInteger (1, 300)
                    ]
        it "accepts effects that balance per year and agree with the current posting" $
            withContext $ \context ->
                proposeWith context id `shouldSatisfy` either (const False) (const True)
        it "RS1 rejects effects whose debits and credits differ within a year" $
            withContext $ \context ->
                proposeWith
                    context
                    (\i -> i {inputPeriodEffects = [effect 2026 supplies 100, effect 2026 payable (-90)]})
                    `shouldRejectWith` UnbalancedPeriodEffects (fy 2026)
        it "RS1 holds exactly when each year's effects net to zero" $
            checkCoverage $
                forAll amounts $ \(expense, liability) ->
                    let
                        changes i =
                            i
                                { inputOutcome =
                                    Postings (line ownerDraw Debit liability :| [line payable Credit liability]) Nothing
                                , inputPeriodEffects = [effect 2026 supplies expense, effect 2026 payable (negate liability)]
                                }
                    in
                        cover 20 (expense == liability) "balanced" $
                            cover 20 (expense /= liability) "unbalanced" $
                                ioProperty $
                                    withContext $ \context ->
                                        either (const False) (const True) (proposeWith context changes)
                                            `shouldBe` (expense == liability)
        it "RS2 rejects effects on a liability that differ from the current posting" $
            withContext $ \context ->
                proposeWith
                    context
                    (\i -> i {inputOutcome = Postings (line ownerDraw Debit 90 :| [line payable Credit 90]) Nothing})
                    `shouldRejectWith` PeriodEffectsDisagreeWithPostings payable
        it "RS2 requires effects for an asset the current posting touches" $
            withContext $ \context ->
                proposeWith
                    context
                    ( \i ->
                        i
                            { inputOutcome =
                                Postings
                                    (line ownerDraw Debit 100 :| [line payable Credit 100, line bank Credit 5, line ownerDraw Debit 5])
                                    Nothing
                            }
                    )
                    `shouldRejectWith` PeriodEffectsDisagreeWithPostings bank
        it "RS3 rejects effects before a year declared impracticable" $
            withContext $ \context ->
                proposeWith
                    context
                    ( \i ->
                        i
                            { inputImpracticable = Just (fy 2026, why)
                            , inputPeriodEffects = inputPeriodEffects i <> [effect 2025 supplies 10, effect 2025 payable (-10)]
                            , inputOutcome = Postings (line ownerDraw Debit 110 :| [line payable Credit 110]) Nothing
                            }
                    )
                    `shouldRejectWith` EffectBeforeImpracticable (fy 2025)
        it "RS3 accepts effects from the year declared impracticable on" $
            withContext $ \context ->
                proposeWith context (\i -> i {inputImpracticable = Just (fy 2026, why)})
                    `shouldSatisfy` either (const False) (const True)
        it "rejects effects attributed to the decision's own or a later year" $
            withContext $ \context ->
                proposeWith
                    context
                    (\i -> i {inputPeriodEffects = [effect 2027 supplies 100, effect 2027 payable (-100)]})
                    `shouldRejectWith` EffectYearNotPrior (fy 2027)
        it "rejects an unknown year and an unknown account" $
            withContext $ \context -> do
                proposeWith
                    context
                    (\i -> i {inputPeriodEffects = [PeriodEffect (Y.FiscalYearId "FY1999") supplies (yen 0) Nothing]})
                    `shouldRejectWith` UnknownEffectYear (Y.FiscalYearId "FY1999")
                proposeWith
                    context
                    (\i -> i {inputPeriodEffects = inputPeriodEffects i <> [effect 2026 (aid 9999) 0]})
                    `shouldRejectWith` UnknownEffectAccount (aid 9999)
        it "rejects period effects on a decision that is neither an error correction nor a policy change" $
            withContext $ \context -> do
                proposeWith context (\i -> i {inputChange = Just EstimateChange})
                    `shouldRejectWith` PeriodEffectsWithoutRestatement
                proposeWith context (\i -> i {inputChange = Nothing})
                    `shouldRejectWith` PeriodEffectsWithoutRestatement
        it "does not require period effects of an ordinary decision" $
            withContext $ \context ->
                decide context (ProposeDecision (decisionId 1) input) emptyDecisionState
                    `shouldSatisfy` either (const False) (const True)
