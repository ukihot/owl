module Domain.AssessmentSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Domain.Assessment
import Domain.Fact (KnowledgeInput (..))
import Domain.Period.FiscalYear (PeriodId (..))
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Ref (EntityRef (..))
import Support.Fixtures


spec :: Spec
spec = describe "FR-CHG-002 FR-CHG-003" $ do
    let
        date = day 2027 3 1
        subject = RefJournal (mkId 1)
        assessment = mkId 2
        period = AffectedPeriod (PeriodId "2027-02") Nothing [(mkId 3, Approved)]
        ctx = AssessmentContext (\s -> if s == subject then Just period else Nothing) (const Nothing)
        observation conclusion existed =
            ErrorInput
                (subject :| [])
                (KnowledgeInput date Nothing)
                existed
                (Yes why)
                (Undetermined why)
                conclusion
        proposal content = ProposeAssessment assessment (AssessmentInput content why [] (declaredUser "owner") date)
        run content = decide ctx (proposal content) emptyAssessments
    it "E1 E2 E3 rejects contradictions between the conclusion, information and report stage" $ do
        run (observation PriorPeriodError (No why)) `shouldBe` Left [InformationDidNotExist]
        run (observation CurrentPeriodError (Yes why)) `shouldBe` Left [ConflictsWithReportStage]
        decide
            ctx {periodFor = const (Just period {reportedIn = []})}
            (proposal (observation PriorPeriodError (Yes why)))
            emptyAssessments
            `shouldBe` Left [ConflictsWithReportStage]
    it "M1 M2 freezes the periods and records a human conclusion with an exact ratio" $ do
        case run (observation PriorPeriodError (Yes why)) of
            Right [proposed] -> do
                let
                    proposedState = applyEvent emptyAssessments proposed
                    value = Measure "影響額" (yen 1) "当期利益" (yen 3)
                    claim = MaterialityInput (assessment :| []) [] [value] [QualitativeFactor Fraud False "検討済み"] NotMaterial
                    evaluate = ProposeAssessment (mkId 4) (AssessmentInput claim why [] (declaredUser "owner") date)
                decide ctx evaluate proposedState `shouldBe` Left [InvalidErrorAssessment assessment]
                case decide ctx (ConfirmAssessment assessment) proposedState of
                    Right [confirmed] -> do
                        let
                            state = applyEvent proposedState confirmed
                        (assessmentPeriods <$> findAssessment assessment state) `shouldBe` Just [period]
                        measureRatio value `shouldBe` Just (1 / 3)
                        measureRatio (Measure "影響額" (yen 2) "残高" (yen 0)) `shouldBe` Nothing
                        case decide ctx evaluate state of
                            Right [e] ->
                                (assessmentContent <$> findAssessment (mkId 4) (applyEvent state e))
                                    `shouldBe` Just
                                        (MaterialityContent (assessment :| []) [] [value] [QualitativeFactor Fraud False "検討済み"] NotMaterial)
                            other -> expectationFailure (show other)
                    other -> expectationFailure (show other)
            other -> expectationFailure (show other)
    describe "CHK-CHG-01 CHK-CHG-02 FR-CHG-004 処理を決めずに警告だけを導出する" $ do
        let
            judged conclusion state = do
                proposedEvents <-
                    decide
                        ctx
                        ( ProposeAssessment
                            (mkId 4)
                            ( AssessmentInput
                                (MaterialityInput (assessment :| []) [] [] [] conclusion)
                                why
                                []
                                (declaredUser "owner")
                                date
                            )
                        )
                        state
                let
                    proposedState = foldl' applyEvent state proposedEvents
                confirmedEvents <- decide ctx (ConfirmAssessment (mkId 4)) proposedState
                pure (foldl' applyEvent proposedState confirmedEvents)
            confirmedAs = confirmedIn ctx
            confirmedIn assessContext conclusion = do
                proposedEvents <-
                    decide assessContext (proposal (observation conclusion (Yes why))) emptyAssessments
                let
                    proposedState = foldl' applyEvent emptyAssessments proposedEvents
                confirmedEvents <- decide assessContext (ConfirmAssessment assessment) proposedState
                pure (foldl' applyEvent proposedState confirmedEvents)
        it "warns about a confirmed prior period error without a materiality judgement" $
            case confirmedAs PriorPeriodError of
                Right state -> do
                    priorPeriodErrorsWithoutMateriality state `shouldBe` [assessment]
                    materialPriorPeriodErrors state `shouldBe` []
                    case (judged Material state, judged NotMaterial state) of
                        (Right material, Right notMaterial) -> do
                            priorPeriodErrorsWithoutMateriality material `shouldBe` []
                            materialPriorPeriodErrors material `shouldBe` [assessment]
                            priorPeriodErrorsWithoutMateriality notMaterial `shouldBe` []
                            materialPriorPeriodErrors notMaterial `shouldBe` []
                        other -> expectationFailure (show other)
                Left errors -> expectationFailure (show errors)
        it "does not warn about a proposal or a current period error" $ do
            case run (observation PriorPeriodError (Yes why)) of
                Right events -> priorPeriodErrorsWithoutMateriality (foldl' applyEvent emptyAssessments events) `shouldBe` []
                Left errors -> expectationFailure (show errors)
            case confirmedIn ctx {periodFor = const (Just period {reportedIn = []})} CurrentPeriodError of
                Right state -> do
                    priorPeriodErrorsWithoutMateriality state `shouldBe` []
                    materialPriorPeriodErrors state `shouldBe` []
                Left errors -> expectationFailure (show errors)
