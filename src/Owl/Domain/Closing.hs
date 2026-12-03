{-# LANGUAGE OverloadedRecordDot #-}

-- | 期間・年度の締めと再開（設計書 6.11）。
module Owl.Domain.Closing
    ( CloseId
    , CloseTarget (..)
    , CloseStatus (..)
    , Ack (..)
    , CloseReportIds (..)
    , PeriodClose
    , closeId
    , closeTarget
    , closeSequence
    , closeChecks
    , closeAcknowledgements
    , closePolicies
    , closeReports
    , closeStatus
    , closeCoverage
    , ClosingState
    , emptyClosings
    , findClose
    , allCloses
    , closedPeriods
    , closedThrough
    , ClosingContext (..)
    , ClosingCommand (..)
    , ClosingEvent (..)
    , ClosingEffect (..)
    , ClosingError (..)
    , decide
    , applyEvent
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Data (Data)
import Data.Foldable (find, toList)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Time.Calendar (Day, addDays, addGregorianMonthsClip)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Owl.Domain.Shared.Check
import Owl.Domain.Shared.DateRange (DateRange, containsDay, mkDateRange, rangeEnd)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Reason (Reason)

import Owl.Domain.Period.FiscalYear qualified as FY
import Owl.Domain.Reporting qualified as Report


type CloseId = Id 'KClose


data CloseTarget = MonthlyPeriod FY.PeriodId | AnnualPeriod FY.FiscalYearId
    deriving stock (Data, Eq, Generic, Show)


data CloseStatus = Active | Reopened Reason deriving stock (Data, Eq, Generic, Show)


data Ack = Ack CheckId Reason deriving stock (Data, Eq, Generic, Show)


data CloseReportIds = CloseReportIds Report.ReportId Report.ReportId Report.ReportId
    deriving stock (Data, Eq, Generic, Show)


data PeriodClose = PeriodClose
    { closeKey :: CloseId
    , targetScope :: CloseTarget
    , coveredDates :: DateRange
    , sequenceNumber :: Integer
    , completedChecks :: [CheckResult]
    , recordedAcks :: [Ack]
    , governingPolicies :: [PolicyRef]
    , finalizedReports :: [Report.ReportId]
    , recordedStatus :: CloseStatus
    }
    deriving stock (Data, Eq, Generic, Show)


closeId :: PeriodClose -> CloseId
closeId = (.closeKey)


closeTarget :: PeriodClose -> CloseTarget
closeTarget = (.targetScope)


closeCoverage :: PeriodClose -> DateRange
closeCoverage = (.coveredDates)


closeSequence :: PeriodClose -> Integer
closeSequence = (.sequenceNumber)


closeChecks :: PeriodClose -> [CheckResult]
closeChecks = (.completedChecks)


closeAcknowledgements :: PeriodClose -> [Ack]
closeAcknowledgements = (.recordedAcks)


closePolicies :: PeriodClose -> [PolicyRef]
closePolicies = (.governingPolicies)


closeReports :: PeriodClose -> [Report.ReportId]
closeReports = (.finalizedReports)


closeStatus :: PeriodClose -> CloseStatus
closeStatus = (.recordedStatus)


newtype ClosingState = ClosingState (Map CloseId PeriodClose)
    deriving stock (Data, Eq, Generic, Show)


emptyClosings :: ClosingState
emptyClosings = ClosingState Map.empty


findClose :: CloseId -> ClosingState -> Maybe PeriodClose
findClose i (ClosingState closings) = Map.lookup i closings


-- | 再開された締めも含むすべての締め。
allCloses :: ClosingState -> [PeriodClose]
allCloses (ClosingState closings) = Map.elems closings


closedPeriods :: ClosingState -> Set FY.PeriodId
closedPeriods state =
    Set.fromList
        [period | closure <- activeClosures state, MonthlyPeriod period <- [closeTarget closure]]


closedThrough :: ClosingState -> Maybe Day
closedThrough state = case latestFirst (activeClosures state) of
    [] -> Nothing
    closure : _ -> Just (rangeEnd (closeCoverage closure))


activeClosures :: ClosingState -> [PeriodClose]
activeClosures (ClosingState closings) = filter ((== Active) . closeStatus) (Map.elems closings)


latestFirst :: [PeriodClose] -> [PeriodClose]
latestFirst = sortOn (Down . rangeEnd . closeCoverage)


data ClosingContext = ClosingContext
    { closingYears :: FY.FiscalYearState
    , reportContext :: Report.ReportContext
    , readinessFor :: DateRange -> [CheckResult]
    , policiesFor :: DateRange -> [PolicyRef]
    }


data ClosingCommand
    = ClosePeriod CloseId FY.PeriodId CloseReportIds [Ack]
    | CloseYear CloseId FY.FiscalYearId CloseReportIds [Ack]
    | ReopenClose CloseId Reason
    deriving stock (Data, Eq, Generic, Show)


data ClosingEvent
    = PeriodClosed PeriodClose
    | FiscalYearClosed PeriodClose
    | PeriodReopened CloseId Reason
    | FiscalYearReopened CloseId Reason
    deriving stock (Data, Eq, Generic, Show)


data ClosingEffect
    = ClosingChanged ClosingEvent
    | ClosingReport Report.ReportEvent
    | ClosingPeriod FY.PeriodEvent
    deriving stock (Data, Eq, Generic, Show)


data ClosingError
    = CloseBlocked [CheckResult]
    | Unacknowledged [CheckResult]
    | AlreadyClosed CloseId
    | PreviousPeriodOpen FY.PeriodId
    | YearHasOpenPeriods [FY.PeriodId]
    | LaterPeriodClosed CloseId
    | FiscalYearStillClosed CloseId
    | UnknownPeriod FY.PeriodId
    | UnknownFiscalYear FY.FiscalYearId
    | DuplicateCloseId CloseId
    | CloseNotFound CloseId
    | CloseAlreadyReopened CloseId
    | ClosingReportError Report.ReportError
    | NextFiscalYearError FY.PeriodError
    | InvalidCloseRange
    deriving stock (Data, Eq, Generic, Show)


decide
    :: ClosingContext
    -> ClosingCommand
    -> ClosingState
    -> Report.ReportState
    -> Either [ClosingError] [ClosingEffect]
decide context command state reports = case command of
    ClosePeriod i period ids acks -> do
        current <- maybe (Left [UnknownPeriod period]) Right (find ((== period) . FY.periodId) periods)
        range <- checkedRange (FY.periodStart current) (FY.periodEnd current)
        createClose context i (MonthlyPeriod period) range ids acks state reports $ do
            case reverse (takeWhile ((< FY.periodStart current) . FY.periodStart) periods) of
                previous : _
                    | Set.notMember (FY.periodId previous) (closedPeriods state) ->
                        Left [PreviousPeriodOpen (FY.periodId previous)]
                _ -> Right []
    CloseYear i year ids acks -> do
        current <- maybe (Left [UnknownFiscalYear year]) Right (find ((== year) . FY.fiscalYearId) years)
        range <- checkedRange (FY.yearStart current) (FY.yearEnd current)
        createClose context i (AnnualPeriod year) range ids acks state reports $ do
            case [ FY.periodId p
                 | p <- toList (FY.periods current)
                 , Set.notMember (FY.periodId p) (closedPeriods state)
                 ] of
                [] -> addSuccessor current
                open -> Left [YearHasOpenPeriods open]
    ReopenClose i reason -> reopenClose i reason state
    where
        years = FY.fiscalYears (closingYears context)
        periods = concatMap (toList . FY.periods) years
        checkedRange start end = maybe (Left [InvalidCloseRange]) Right (mkDateRange start end)
        addSuccessor current
            | any ((== nextStart) . FY.yearStart) years = Right []
            | otherwise =
                ((: []) . ClosingPeriod)
                    <$> first
                        (map NextFiscalYearError)
                        ( FY.decide
                            (FY.AddFiscalYear nextStart (addDays (-1) (addGregorianMonthsClip 12 nextStart)))
                            (closingYears context)
                        )
            where
                nextStart = addDays 1 (FY.yearEnd current)


createClose
    :: ClosingContext
    -> CloseId
    -> CloseTarget
    -> DateRange
    -> CloseReportIds
    -> [Ack]
    -> ClosingState
    -> Report.ReportState
    -> Either [ClosingError] [ClosingEffect]
    -> Either [ClosingError] [ClosingEffect]
createClose context i target coverage requested acks state@(ClosingState closings) reports validateOrder
    | not (null blocking) = Left [CloseBlocked blocking]
    | not (null pending) = Left [Unacknowledged pending]
    | Just existing <- find ((== target) . closeTarget) (activeClosures state) =
        Left [AlreadyClosed (closeId existing)]
    | Map.member i closings = Left [DuplicateCloseId i]
    | otherwise = do
        orderEvents <- validateOrder
        (ids, reportEvents) <- prepareReports context coverage requested reports
        let
            sequenceNo =
                1 + maximum (0 : [closeSequence close | close <- Map.elems closings, closeTarget close == target])
        let
            record = PeriodClose i target coverage sequenceNo checks acks (policiesFor context coverage) ids Active
        let
            event = case target of MonthlyPeriod _ -> PeriodClosed record; AnnualPeriod _ -> FiscalYearClosed record
        pure (ClosingChanged event : reportEvents <> orderEvents)
    where
        checks = readinessFor context coverage
        acknowledged = Set.fromList [key | Ack key _ <- acks]
        blocking = filter (isBlocking . checkStatus) checks
        pending =
            [ result
            | result <- checks
            , requiresAcknowledgement (checkStatus result)
            , Set.notMember (checkId result) acknowledged
            ]


prepareReports
    :: ClosingContext
    -> DateRange
    -> CloseReportIds
    -> Report.ReportState
    -> Either [ClosingError] ([Report.ReportId], [ClosingEffect])
prepareReports context range (CloseReportIds trial balance income) state = do
    (_, ids, events) <- foldM collect (state, [], []) requested
    pure (reverse ids, reverse events)
    where
        snapshots = (reportContext context) {Report.snapshotPolicies = policiesFor context range}
        spec kind scope =
            Report.ReportSpec
                kind
                scope
                Report.PostedOnly
                (Report.snapshotTransaction snapshots)
                Report.currentSpecificationVersion
        asOf = Report.AsOfDay (rangeEnd range)
        requested =
            [ (trial, spec Report.TrialBalance asOf)
            , (balance, spec Report.BalanceSheet asOf)
            , (income, spec Report.IncomeStatement (Report.During range))
            ]
        collect (working, ids, events) (i, specification) =
            case Report.finalize snapshots i specification working of
                Left failure -> Left [ClosingReportError failure]
                Right (Report.ExistingReport existing) -> Right (working, existing : ids, events)
                Right (Report.NewReport event) -> Right (Report.applyEvent working event, i : ids, ClosingReport event : events)


reopenClose :: CloseId -> Reason -> ClosingState -> Either [ClosingError] [ClosingEffect]
reopenClose i reason state = case findClose i state of
    Nothing -> Left [CloseNotFound i]
    Just close
        | closeStatus close /= Active -> Left [CloseAlreadyReopened i]
        | Just later <-
            find
                (\other -> rangeEnd (closeCoverage other) > rangeEnd (closeCoverage close))
                (latestFirst active) ->
            Left [LaterPeriodClosed (closeId later)]
        | otherwise -> case closeTarget close of
            AnnualPeriod _ -> Right [ClosingChanged (FiscalYearReopened i reason)]
            MonthlyPeriod _ -> case find (activeYearContains close) active of
                Just year -> Left [FiscalYearStillClosed (closeId year)]
                Nothing -> Right [ClosingChanged (PeriodReopened i reason)]
    where
        active = activeClosures state
        activeYearContains month year = case closeTarget year of
            AnnualPeriod _ -> containsDay (closeCoverage year) (rangeEnd (closeCoverage month))
            MonthlyPeriod _ -> False


applyEvent :: ClosingState -> ClosingEvent -> ClosingState
applyEvent (ClosingState closings) event = ClosingState $ case event of
    PeriodClosed closed -> Map.insert (closeId closed) closed closings
    FiscalYearClosed closed -> Map.insert (closeId closed) closed closings
    PeriodReopened i reason -> Map.adjust (reopen reason) i closings
    FiscalYearReopened i reason -> Map.adjust (reopen reason) i closings
    where
        reopen reason closed = closed {recordedStatus = Reopened reason}
