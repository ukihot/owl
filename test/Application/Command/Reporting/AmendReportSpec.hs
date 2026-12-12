module Application.Command.Reporting.AmendReportSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec hiding (after, before)

import Application.Command.Assessment.ConfirmAssessment (confirmAssessment)
import Application.Command.Assessment.ProposeAssessment (proposeAssessment)
import Application.Command.Decision.RecordDecision (recordDecision)
import Application.Command.Env
import Application.Command.Error
import Application.Command.Period.AddFiscalYear (addFiscalYear)
import Application.Command.Reporting.AmendReport
import Application.Command.Reporting.ApproveReport
import Application.Command.Reporting.FinalizeReport
import Application.Command.Reporting.IssueReport
import Application.Port.Assessment.ConfirmAssessment
import Application.Port.Assessment.ProposeAssessment
import Application.Port.Decision.RecordDecision
import Application.Port.Period.AddFiscalYear
import Application.Port.Reporting.AmendReport
import Application.Port.Reporting.ApproveReport
import Application.Port.Reporting.FinalizeReport
import Application.Port.Reporting.IssueReport
import Application.Port.Resolve.Input
import Application.Port.Resolve.Reference
    ( displayAssessmentIn
    , displayDecisionIn
    , resolveAssessment
    , resolveReport
    )
import Domain.Assessment
    ( ErrorConclusion (..)
    , FactorKind (..)
    , Materiality (..)
    , QualitativeFactor (..)
    )
import Domain.Book
    ( BookError (..)
    , BookState
    , bookAssessments
    , bookDecisions
    , bookReports
    , checkBook
    , emptyCheckInputs
    )
import Domain.Book.Account (Side (..))
import Domain.Decision (DecisionKind (..))
import Domain.Policy (StandardRef (..), Treatment (..))
import Domain.Reporting hiding (amendReport, approveReport, issueReport)
import Domain.Shared.Check (CheckResult (..), CheckStatus (..))
import Domain.Shared.Money (minor)
import Query.ReportLineageView
import Support.AppFixtures

import Domain.Decision qualified as Decision


-- | 2027 年 2 月末の貸借対照表を交付し、FY2028 に FY2027 の未払の計上漏れ 5000 を見つけた帳簿と、交付した版の参照。
issuedThenFound :: Maybe Materiality -> IO (BookState, Text, Text)
issuedThenFound judgement = do
    sc <- scenario
    let
        yearEnd = fromGregorian 2027 2 28
    frozen <-
        expectCommitted
            ( finalizeReport
                (envOn 4)
                (scState sc)
                (FinalizeReportRequest BalanceSheet (AsOf yearEnd) PostedOnly Nothing [] Nothing)
            )
    let
        ref = responseReport (committedResponse frozen)
    approved <-
        expectCommitted (approveReport (envOn 5) (committedState frozen) (ApproveReportRequest ref yearEnd))
    issued <-
        expectCommitted
            ( issueReport
                (envOn 6)
                (committedState approved)
                (IssueReportRequest ref (Issuance (fromGregorian 2028 1 5) Submission "提出先" Nothing Nothing))
            )
    nextYear <-
        expectCommitted
            ( addFiscalYear
                (envOn 7)
                (committedState issued)
                (AddFiscalYearRequest (fromGregorian 2028 1 1) (fromGregorian 2028 12 31))
            )
    assessment <-
        expectCommitted
            ( proposeAssessment
                (envOn 8)
                (committedState nextYear)
                (ProposeAssessmentRequest (errorAssessment (scPurchase sc)) {asContent = priorPeriod (scPurchase sc)})
            )
    errorRef <-
        expectResolved
            ( resolveAssessment
                (bookAssessments (committedState assessment))
                (responseProposedAssessment (committedResponse assessment))
            )
    confirmed <-
        expectCommitted
            ( confirmAssessment
                (envOn 9)
                (committedState assessment)
                ( ConfirmAssessmentRequest
                    (displayAssessmentIn (bookAssessments (committedState assessment)) errorRef)
                )
            )
    weighed <- case judgement of
        Nothing -> pure (committedState confirmed)
        Just materiality -> do
            judged <-
                expectCommitted
                    ( proposeAssessment
                        (envOn 10)
                        (committedState confirmed)
                        ( ProposeAssessmentRequest
                            ( AssessmentRequest
                                ( MaterialityRequest
                                    (displayAssessmentIn (bookAssessments (committedState confirmed)) errorRef :| [])
                                    []
                                    [MeasureRequest "誤謬の金額" 5000 "税引前利益" 0]
                                    [QualitativeFactor Fraud False "不正の兆候なし"]
                                    materiality
                                )
                                "利益への影響"
                                [IAS8]
                            )
                        )
                    )
            materialityRef <-
                expectResolved
                    ( resolveAssessment
                        (bookAssessments (committedState judged))
                        (responseProposedAssessment (committedResponse judged))
                    )
            weighed' <-
                expectCommitted
                    ( confirmAssessment
                        (envOn 11)
                        (committedState judged)
                        ( ConfirmAssessmentRequest
                            (displayAssessmentIn (bookAssessments (committedState judged)) materialityRef)
                        )
                    )
            pure (committedState weighed')
    corrected <-
        expectCommitted
            ( recordDecision
                (envOn 12)
                weighed
                ( RecordDecisionRequest
                    (correction (scPurchaseFact sc) (displayAssessmentIn (bookAssessments weighed) errorRef))
                    (Just (JournalRequest "過年度の未払の計上漏れ" True))
                )
            )
    pure (committedState corrected, ref, responseRecordedDecision (committedResponse corrected))
    where
        priorPeriod subject =
            ErrorRequest
                (subject :| [])
                Nothing
                (YesBecause "請求書は締めの前に届いていた")
                (YesBecause "請求書の金額を確認できた")
                (NoBecause "未払の計上漏れ")
                PriorPeriodError


-- | FY2028 に資本で訂正し、FY2027 に消耗品費 +5000・未払金 -5000 の期間別影響額を付ける。
correction :: Text -> Text -> DecisionRequest
correction fact assessment =
    DecisionRequest {
        drSubjects = fact :| []
        , drKind = Recognition
        , drTreatment = Expense
        , drOutcome = PostLines (line "3001" Debit 5000 :| [line "2012" Credit 5000])
        , drReason = Just "過年度の未払の計上漏れを訂正する"
        , drBasisFacts = []
        , drEffectiveOn = fromGregorian 2028 1 10
        , drManual = True
        , drChange = Just (ChangeErrorCorrection (assessment :| []))
        , drPeriodEffects =
            [PeriodEffectRequest "FY2027" "5110" 5000, PeriodEffectRequest "FY2027" "2012" (-5000)]
        , drImpracticable = Nothing
        }
    where
        line account side amount = LineRequest account side amount Nothing Nothing Nothing Nothing Nothing


-- | 重要な過年度誤謬に修正再表示の版がないことの警告（CHK-CHG-01）。
statusOf :: BookState -> [CheckStatus]
statusOf state = [checkStatus r | r <- checkBook emptyCheckInputs state, checkId r == "CHK-CHG-01"]


spec :: Spec
spec = describe "FR-RPT-023〜026 FR-CHG-004 修正した報告版の確定" $ do
    it
        "FR-RPT-023 restates the issued balance sheet with the decision's period effects and keeps the issued one"
        $ do
            (state, ref, decision) <- issuedThenFound (Just Material)
            statusOf state `shouldBe` [Warning]
            original <- expectResolved (resolveReport (bookReports state) ref)
            amended <-
                expectCommitted
                    (amendReport (envOn 13) state (AmendReportRequest ref (RestateWith (decision :| [])) Nothing []))
            let
                amendedState = committedState amended
                reports = bookReports amendedState
            restated <-
                expectResolved (resolveReport reports (responseAmendedReport (committedResponse amended)))
            case (findReport original reports, findReport restated reports, findReport original (bookReports state)) of
                (Just issued, Just new, Just previous) -> do
                    issued `shouldBe` previous
                    map (minor . figureAmount) (statementFigures (finalizedStatement new))
                        `shouldBe` zipWith
                            (+)
                            (map (minor . figureAmount) (statementFigures (finalizedStatement issued)))
                            [0, 5000, -5000]
                    reportLineage (finalizedEdition new) `shouldSatisfy` \case Restates i _ -> i == original; _ -> False
                other -> expectationFailure (show other)
            statusOf amendedState `shouldBe` [Passed]
            -- FR-RPT-026：系譜と、各表示行の As-reported・修正後・期間別影響額
            case reportLineageView restated reports of
                Nothing -> expectationFailure "no lineage view"
                Just view -> do
                    lineageAncestors view `shouldBe` [original]
                    lineageAsReported view `shouldBe` Just original
                    length (lineageDecisions view) `shouldBe` 1
                    lineageIssuances view `shouldBe` []
                    [ ( minor <$> compositionAsReported c
                      , minor (compositionAmount c)
                      , map (minor . snd) (compositionEffects c)
                      )
                      | c <- lineageLines view
                      , compositionKey c == "account:2012"
                      ]
                        `shouldBe` [(Just 40000, 45000, [5000])]
            fmap lineageAsReported (reportLineageView original reports) `shouldBe` Just Nothing
    it
        "rejects a restatement whose decision is not an error correction with a judged prior-period error"
        $ do
            (state, ref, _) <- issuedThenFound (Just Material)
            case amendReport (envOn 13) state (AmendReportRequest ref (RestateWith ("DEC-unknown" :| [])) Nothing []) of
                Left (InvalidRequest _) -> pure ()
                other -> expectationFailure (show other)
            let
                ordinary =
                    [ displayDecisionIn (bookDecisions state) (Decision.decisionId d)
                    | d <- Decision.allDecisions (bookDecisions state)
                    , Decision.decisionChange d == Nothing
                    ]
            case ordinary of
                d : _ -> case amendReport (envOn 13) state (AmendReportRequest ref (RestateWith (d :| [])) Nothing []) of
                    Left (Rejected errors) -> errors `shouldSatisfy` any (\case RestatementNeedsErrorCorrection _ -> True; _ -> False)
                    other -> expectationFailure (show other)
                [] -> expectationFailure "no ordinary decision"
    it "FR-RPT-023 rejects a restatement of an error without a materiality judgement" $ do
        (state, ref, decision) <- issuedThenFound Nothing
        case amendReport (envOn 13) state (AmendReportRequest ref (RestateWith (decision :| [])) Nothing []) of
            Left (Rejected errors) -> errors `shouldSatisfy` any (\case RestatementNeedsJudgedPriorPeriodError _ -> True; _ -> False)
            other -> expectationFailure (show other)
    it "FR-RPT-025 reclassifies with a reason and rejects an empty one" $ do
        (state, ref, _) <- issuedThenFound (Just NotMaterial)
        _ <-
            expectCommitted
                (amendReport (envOn 13) state (AmendReportRequest ref (ReclassifyBecause "表示区分の見直し") Nothing []))
        case amendReport (envOn 13) state (AmendReportRequest ref (ReclassifyBecause " ") Nothing []) of
            Left (InvalidRequest _) -> pure ()
            other -> expectationFailure (show other)
    it "FR-RPT-024 rejects a retrospective application for a policy version that is not retrospective" $ do
        (state, ref, decision) <- issuedThenFound (Just Material)
        case amendReport
            (envOn 13)
            state
            (AmendReportRequest ref (ApplyRetrospectively "default" 1 (decision :| [])) Nothing []) of
            Left (Rejected errors) -> errors `shouldSatisfy` any (\case PolicyNotRetrospective _ -> True; _ -> False)
            other -> expectationFailure (show other)
