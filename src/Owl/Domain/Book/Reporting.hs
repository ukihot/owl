-- | 報告の確定・修正と、締めの前提の検査（設計書 6.12, 6.17.8）。
module Owl.Domain.Book.Reporting
    ( bookReportContext
    , finalizeBookReport
    , amendBookReport
    , readiness
    , checkBook
    )
where

import Data.Bifunctor (first)
import Data.Foldable (toList, traverse_)

import Owl.Domain.Book.Command
import Owl.Domain.Book.Context
import Owl.Domain.Book.Readiness (CheckInputs (..))
import Owl.Domain.Book.State
import Owl.Domain.Shared.Change (ChangeCategory (..))
import Owl.Domain.Shared.Check (CheckResult)
import Owl.Domain.Shared.DateRange (DateRange, mkDateRange)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Validation (check, failure, ok, toEither)

import Owl.Domain.Assessment qualified as A
import Owl.Domain.Book.Readiness qualified as Readiness
import Owl.Domain.Decision qualified as Decision
import Owl.Domain.Period.FiscalYear qualified as Period
import Owl.Domain.Policy qualified as Policy
import Owl.Domain.Reporting qualified as Report


bookReportContext :: [PolicyRef] -> BookState -> Either [BookError] Report.ReportContext
bookReportContext policies state = case bookHead state of
    Nothing -> Left [MissingReportBase]
    Just base ->
        Right (Report.ReportContext (bookChart state) (bookLedger state) (bookYears state) base policies)


finalizeBookReport
    :: Report.ReportId
    -> Report.ReportSpec
    -> Report.ReportEdition
    -> BookState
    -> Either [BookError] Report.Finalization
finalizeBookReport i specification edition state = do
    snapshot <- bookReportContext policies state
    first
        (pure . BookReportError)
        (Report.finalizeEdition snapshot i specification edition (bookReports state))
    where
        range = case Report.reportRange specification of
            Report.During covered -> Just covered
            Report.AsOfDay date -> do
                start <- Period.findFirstDay (bookYears state)
                mkDateRange start date
        policies = maybe [] (\covered -> bookPoliciesDuring covered state) range


{- | 交付済みの報告版を修正した版の確定（6.17.8）。系譜が指す判断の前提を帳簿の状態で確かめ、判断の期間別影響額を渡す。
修正再表示：確定した判断が誤謬の訂正で、参照する評価が重要性の判断のある過年度誤謬（結論は問わない）。
遡及適用：方針の版が遡及適用で、確定した判断がその版への方針の変更。
-}
amendBookReport
    :: Report.ReportId -> Report.ReportEdition -> BookState -> Either [BookError] Report.Finalization
amendBookReport i edition state = do
    toEither prerequisites
    first (pure . BookReportError) (Report.amendReport context i edition (bookReports state))
    where
        lineage = Report.reportLineage edition
        referenced = case lineage of
            Report.Restates _ ds -> toList ds
            Report.RetrospectivelyApplies _ _ ds -> toList ds
            _ -> []
        found =
            [ (d, decision)
            | d <- referenced
            , Just decision <- [Decision.findDecision d (bookDecisions state)]
            , Decision.decisionStatus decision == Decision.Confirmed
            ]
        judged = A.judgedPriorPeriodErrors (bookAssessments state)
        prerequisites =
            traverse_ (\d -> check (d `elem` map fst found) (AmendmentDecisionUnavailable d)) referenced
                *> case lineage of
                    Report.Restates _ _ -> traverse_ restating found
                    Report.RetrospectivelyApplies _ ref _ ->
                        check (transitionOf ref == Just Policy.Retrospective) (PolicyNotRetrospective ref)
                            *> traverse_
                                ( \(d, decision) ->
                                    check
                                        (Decision.decisionChange decision == Just (PolicyChange ref))
                                        (RetrospectiveNeedsPolicyChange d)
                                )
                                found
                    _ -> ok ()
        restating (d, decision) = case Decision.decisionChange decision of
            Just (ErrorCorrection assessments) ->
                traverse_ (\a -> check (a `elem` judged) (RestatementNeedsJudgedPriorPeriodError a)) assessments
            _ -> failure [RestatementNeedsErrorCorrection d]
        transitionOf ref =
            Policy.policyTransition . Policy.versionContent
                <$> Policy.findPolicyVersion ref (bookPolicies state)
        context =
            Report.AmendContext
                (bookChart state)
                (bookYears state)
                [ (d, effect)
                | (d, decision) <- found
                , effect <- Decision.inputPeriodEffects (Decision.decisionInput decision)
                ]


-- | 修正再表示の版がある過年度誤謬の評価（CHK-CHG-01 の対象から除く）。
restatedErrors :: BookState -> [A.AssessmentId]
restatedErrors state =
    [ a
    | saved <- Report.allReports (bookReports state)
    , Report.Restates _ ds <- [Report.reportLineage (Report.finalizedEdition saved)]
    , d <- toList ds
    , Just decision <- [Decision.findDecision d (bookDecisions state)]
    , Just (ErrorCorrection assessments) <- [Decision.decisionChange decision]
    , a <- toList assessments
    ]


readiness :: CheckInputs -> DateRange -> BookState -> [CheckResult]
readiness inputs range state =
    Readiness.evaluate
        inputs
        range
        Readiness.ReadinessState
            { Readiness.readinessChart = bookChart state
            , Readiness.readinessLedger = bookLedger state
            , Readiness.readinessOffices = bookOffices state
            , Readiness.readinessCounterparties = bookCounterparties state
            , Readiness.readinessFacts = bookFacts state
            , Readiness.readinessDecisions = bookDecisions state
            , Readiness.readinessAssessments = bookAssessments state
            , Readiness.readinessPolicies = bookPolicies state
            , Readiness.readinessIngestion = bookIngestion state
            , Readiness.readinessEvidence = bookEvidence state
            , Readiness.readinessReconciliation = bookReconciliation state
            , Readiness.readinessClearing = bookClearing state
            , Readiness.readinessAssets = bookAssets state
            , Readiness.readinessPeriodOf = findBookPeriod state
            , Readiness.readinessReferenceExists = flip entityExists state
            , Readiness.readinessRestatedErrors = restatedErrors state
            }


checkBook :: CheckInputs -> BookState -> [CheckResult]
checkBook inputs state = case Period.fiscalYears (bookYears state) of
    [] -> externalChecks inputs
    firstYear : remaining -> case mkDateRange
        (Period.yearStart firstYear)
        (foldl' (\_ year -> Period.yearEnd year) (Period.yearEnd firstYear) remaining) of
        Just range -> readiness inputs range state
        Nothing -> externalChecks inputs
