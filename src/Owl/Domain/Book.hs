-- | 帳簿上の各集約を使うコマンドとイベントの再生（設計書 4.3、6.1）。
module Owl.Domain.Book
    ( module Owl.Domain.Book.Settings
    , BookState
    , emptyBookState
    , bookIdentity
    , bookChart
    , bookYears
    , bookPolicies
    , bookFacts
    , bookHead
    , bookLedger
    , bookEvidence
    , bookAssessments
    , bookLegalRules
    , bookDecisions
    , bookIngestion
    , bookClearing
    , bookReconciliation
    , bookAssets
    , bookClosings
    , bookReports
    , bookOffices
    , bookCounterparties
    , CheckInputs (..)
    , emptyCheckInputs
    , readiness
    , checkBook
    , finalizeBookReport
    , entityExists
    , TxLink (..)
    , txParents
    , TxHeader (..)
    , Lineage (..)
    , isDiverged
    , LineageError (..)
    , linearize
    , TransactionError (..)
    , applyTransaction
    , replayTransaction
    , BookCommand (..)
    , BookError (..)
    , decide
    , applyEvent
    )
where

import Control.Monad (foldM, unless, when)
import Data.Bifunctor (bimap, first)
import Data.Data (Data)
import Data.Foldable (find, for_, toList, traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Owl.Domain.Book.Readiness (CheckInputs (..), emptyCheckInputs)
import Owl.Domain.Book.Settings hiding (applyEvent)
import Owl.Domain.Book.StandardChart (standardAccountCommands)
import Owl.Domain.Book.Transaction
import Owl.Domain.Event
import Owl.Domain.Shared.Change (ChangeCategory (..))
import Owl.Domain.Shared.Check (CheckResult)
import Owl.Domain.Shared.DateRange (DateRange, containsDay, mkDateRange)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money (minor, toMoney)
import Owl.Domain.Shared.Reason (Reason, mkReason)
import Owl.Domain.Shared.Ref (EntityRef (..))
import Owl.Domain.Shared.Validation (check, failure, ok, toEither)

import Owl.Domain.Assessment qualified as A
import Owl.Domain.Asset qualified as Asset
import Owl.Domain.Book.Account qualified as Account
import Owl.Domain.Book.Readiness qualified as Readiness
import Owl.Domain.Book.Settings qualified as Settings
import Owl.Domain.Clearing qualified as Clearing
import Owl.Domain.Closing qualified as Closing
import Owl.Domain.Correction qualified as Correction
import Owl.Domain.Counterparty qualified as Counterparty
import Owl.Domain.Decision qualified as Decision
import Owl.Domain.Evidence qualified as Evidence
import Owl.Domain.Fact qualified as Fact
import Owl.Domain.Ingestion qualified as Ingestion
import Owl.Domain.Ledger.Journal qualified as Journal
import Owl.Domain.LegalRule qualified as LegalRule
import Owl.Domain.Office qualified as Office
import Owl.Domain.Period.FiscalYear qualified as Period
import Owl.Domain.Policy qualified as Policy
import Owl.Domain.Reconciliation qualified as Reconciliation
import Owl.Domain.Reporting qualified as Report


data BookState = BookState
    { identityState :: Maybe Book
    , accountState :: Account.ChartState
    , periodState :: Period.FiscalYearState
    , policyState :: Policy.PolicyState
    , factState :: Fact.FactState
    , ledgerState :: Journal.LedgerState
    , evidenceState :: Evidence.EvidenceState
    , assessmentState :: A.AssessmentState
    , legalRuleState :: LegalRule.LegalRuleState
    , decisionState :: Decision.DecisionState
    , ingestionState :: Ingestion.IngestionState
    , clearingState :: Clearing.ClearingState
    , reconciliationState :: Reconciliation.ReconciliationState
    , assetState :: Asset.AssetState
    , closingState :: Closing.ClosingState
    , reportState :: Report.ReportState
    , officeState :: Office.OfficeState
    , counterpartyState :: Counterparty.CounterpartyState
    , headState :: Maybe (Id 'KTx)
    , transactions :: Map (Id 'KTx) TxHeader
    }
    deriving stock (Data, Eq, Generic, Show)


emptyBookState :: BookState
emptyBookState =
    BookState
        Nothing
        Account.emptyChart
        Period.emptyYears
        Policy.emptyPolicyState
        Fact.emptyFactState
        Journal.emptyLedger
        Evidence.emptyEvidenceState
        A.emptyAssessments
        LegalRule.emptyLegalRuleState
        Decision.emptyDecisionState
        Ingestion.emptyIngestion
        Clearing.emptyClearingState
        Reconciliation.emptyReconciliations
        Asset.emptyAssets
        Closing.emptyClosings
        Report.emptyReports
        Office.emptyOffices
        Counterparty.emptyCounterparties
        Nothing
        Map.empty


bookIdentity :: BookState -> Maybe Book
bookIdentity = identityState


bookChart :: BookState -> Account.ChartState
bookChart = accountState


bookYears :: BookState -> Period.FiscalYearState
bookYears = periodState


bookPolicies :: BookState -> Policy.PolicyState
bookPolicies = policyState


bookFacts :: BookState -> Fact.FactState
bookFacts = factState


bookHead :: BookState -> Maybe (Id 'KTx)
bookHead = headState


bookLedger :: BookState -> Journal.LedgerState
bookLedger = ledgerState


bookEvidence :: BookState -> Evidence.EvidenceState
bookEvidence = evidenceState


bookAssessments :: BookState -> A.AssessmentState
bookAssessments = assessmentState


-- | 帳簿が採用した法令の規則の組（写し）。
bookLegalRules :: BookState -> LegalRule.LegalRuleState
bookLegalRules = legalRuleState


bookDecisions :: BookState -> Decision.DecisionState
bookDecisions = decisionState


bookIngestion :: BookState -> Ingestion.IngestionState
bookIngestion = ingestionState


bookClearing :: BookState -> Clearing.ClearingState
bookClearing = clearingState


bookReconciliation :: BookState -> Reconciliation.ReconciliationState
bookReconciliation = reconciliationState


bookAssets :: BookState -> Asset.AssetState
bookAssets = assetState


bookClosings :: BookState -> Closing.ClosingState
bookClosings = closingState


bookReports :: BookState -> Report.ReportState
bookReports = reportState


bookOffices :: BookState -> Office.OfficeState
bookOffices = officeState


bookCounterparties :: BookState -> Counterparty.CounterpartyState
bookCounterparties = counterpartyState


data TransactionError
    = ForeignTransaction BookId BookId
    | DuplicateTransaction (Id 'KTx)
    | WrongTransactionParent (Maybe (Id 'KTx))
    | MissingBookCreation
    | RepeatedBookCreation
    | UnappliedParent (Id 'KTx)
    | UnexpectedGenesis
    | EmptyTransaction
    | MergeWithEvents
    | MergeWithSingleParent
    deriving stock (Data, Eq, Generic, Show)


-- | コマンドの記録：親は現在の末端でなければならない（帳簿の最初の Tx は 'Genesis'）。
applyTransaction
    :: TxHeader -> NonEmpty DomainEvent -> BookState -> Either TransactionError BookState
applyTransaction header events state = do
    admit header (toList events) state
    when (txLink header /= maybe Genesis Follows (bookHead state)) do
        Left (WrongTransactionParent (bookHead state))
    replayTransaction header (toList events) state


{- | 保存した Tx を再生する。親がすべて適用済みであることだけを求めるので、分岐した系列と統合 Tx も再生できる。
順序の妥当性は 'linearize' が決める。
-}
replayTransaction :: TxHeader -> [DomainEvent] -> BookState -> Either TransactionError BookState
replayTransaction header events state = do
    case (txLink header, events) of
        (Merges (_ :| []) _, _) -> Left MergeWithSingleParent
        (Merges _ _, _ : _) -> Left MergeWithEvents
        (Merges _ _, []) -> Right ()
        (_, []) -> Left EmptyTransaction
        _ -> Right ()
    admit header events state
    case txLink header of
        Genesis -> when (not (Map.null (transactions state))) (Left UnexpectedGenesis)
        link -> for_ (txParents link) \p -> unless (Map.member p (transactions state)) (Left (UnappliedParent p))
    when (any createsBook (if isJust (bookIdentity state) then events else drop 1 events)) do
        Left RepeatedBookCreation
    pure
        (foldl' applyEvent state events)
            { headState = Just (txId header)
            , transactions = Map.insert (txId header) header (transactions state)
            }
    where
        createsBook = \case
            BookEvent (BookCreated _) -> True
            _ -> False


-- | 帳簿の一致（最初の Tx は帳簿を作るイベントで始まる）と Tx の重複。
admit :: TxHeader -> [DomainEvent] -> BookState -> Either TransactionError ()
admit header events state = do
    case (bookIdentity state, events) of
        (Just book, _)
            | bookId book /= txBook header -> Left (ForeignTransaction (bookId book) (txBook header))
            | otherwise -> Right ()
        (Nothing, BookEvent (BookCreated book) : _)
            | bookId book == txBook header -> Right ()
            | otherwise -> Left (ForeignTransaction (bookId book) (txBook header))
        (Nothing, _) -> Left MissingBookCreation
    when (Map.member (txId header) (transactions state)) do
        Left (DuplicateTransaction (txId header))


data BookCommand
    = -- | 帳簿・初回事業所・会計年度・標準勘定科目の識別子。
      CreateBook BookId BookInput Office.OfficeId Office.OfficeInput Day Day [Account.AccountId]
    | ChangeBookSetting BookSetting Reason
    | WriteFact Fact.FactCommand
    | WriteJournal Journal.JournalCommand
    | WriteEvidence Evidence.EvidenceCommand
    | AdoptPolicy Policy.PolicyCommand
    | WriteAssessment A.AssessmentCommand
    | WriteLegalRules LegalRule.LegalRuleCommand
    | WriteDecision Decision.DecisionCommand
    | WriteIngestion Ingestion.IngestionCommand
    | WriteReconciliation Reconciliation.ReconciliationCommand
    | WriteAsset Asset.AssetCommand
    | WriteAccount Account.AccountCommand
    | WriteOffice Office.OfficeCommand
    | WriteCounterparty Counterparty.CounterpartyCommand
    | WritePeriod Period.PeriodCommand
    | WriteClearing Clearing.ClearingCommand
    | CorrectJournal Correction.CorrectionCommand
    | WriteClosing CheckInputs Closing.ClosingCommand
    | ApproveReport Report.ReportId Day
    | IssueReport Report.ReportId Report.Issuance
    | FinalizeReport Report.ReportId Report.ReportSpec Report.ReportEdition
    | AmendReport Report.ReportId Report.ReportEdition
    deriving stock (Data, Eq, Generic, Show)


data BookError
    = BookAlreadyCreated
    | BookNotCreated
    | InsufficientStandardAccountIds
    | DefaultPolicyReasonInvalid
    | BookSettingError BookSettingError
    | BookPeriodError Period.PeriodError
    | JournalDecisionUnavailable Decision.DecisionId
    | JournalResourceUnavailable Asset.ResourceId
    | BookJournalError Journal.JournalError
    | BookFactError Fact.FactError
    | BookEvidenceError Evidence.EvidenceError
    | BookPolicyError Policy.PolicyError
    | BookAssessmentError A.AssessmentError
    | BookLegalRuleError LegalRule.AdoptionError
    | BookDecisionError Decision.DecisionError
    | BookIngestionError Ingestion.IngestionError
    | BookReconciliationError Reconciliation.ReconciliationError
    | BookAssetError Asset.AssetError
    | BookAccountError Account.AccountError
    | BookOfficeError Office.OfficeError
    | BookCounterpartyError Counterparty.CounterpartyError
    | BookClearingError Clearing.ClearingError
    | BookCorrectionError Correction.CorrectionError
    | MissingReportBase
    | BookClosingError Closing.ClosingError
    | BookReportError Report.ReportError
    | AmendmentDecisionUnavailable Decision.DecisionId
    | RestatementNeedsErrorCorrection Decision.DecisionId
    | RestatementNeedsJudgedPriorPeriodError A.AssessmentId
    | RetrospectiveNeedsPolicyChange Decision.DecisionId
    | PolicyNotRetrospective PolicyRef
    deriving stock (Data, Eq, Generic, Show)


decide :: BookCommand -> BookState -> Either [BookError] [DomainEvent]
decide command state = case command of
    CreateBook i settings officeId office yearStart yearEnd ids
        | isJust (bookIdentity state) -> Left [BookAlreadyCreated]
        | otherwise -> createInitialState state i settings (officeId, office) yearStart yearEnd ids
    _ -> case bookIdentity state of
        Nothing -> Left [BookNotCreated]
        Just book -> do
            events <- decideInBook book command state
            events <$ validatePlannedResources state events


createInitialState
    :: BookState
    -> BookId
    -> BookInput
    -> (Office.OfficeId, Office.OfficeInput)
    -> Day
    -> Day
    -> [Account.AccountId]
    -> Either [BookError] [DomainEvent]
createInitialState state i settings (officeId, office) start end ids = do
    created <- BookEvent <$> first (map BookSettingError) (Settings.createBook i settings)
    offices <-
        first
            (map BookOfficeError)
            (Office.decide (Office.RegisterOffice officeId office) (bookOffices state))
    period <-
        PeriodEvent
            <$> first (map BookPeriodError) (Period.decide (Period.AddFiscalYear start end) (bookYears state))
    accounts <- maybe (Left [InsufficientStandardAccountIds]) Right (standardAccountCommands ids)
    (_, accountEvents) <- foldM addAccount (bookChart state, []) accounts
    reason <- first (const [DefaultPolicyReasonInvalid]) (mkReason "帳簿作成時の既定方針")
    policies <-
        first
            (map BookPolicyError)
            ( Policy.decide
                Nothing
                (Policy.AdoptPolicyVersion Policy.defaultPolicyId Policy.defaultPolicyContent start reason)
                (bookPolicies state)
            )
    pure
        (created : map OfficeEvent offices <> (period : reverse accountEvents) <> map PolicyEvent policies)
    where
        addAccount (chart, events) account = do
            event <-
                first
                    (map BookAccountError)
                    (Account.decide (const (Account.AccountUsage True False)) account chart)
            pure (Account.applyEvent chart event, AccountEvent event : events)


decideInBook :: Book -> BookCommand -> BookState -> Either [BookError] [DomainEvent]
decideInBook book command state = case command of
    CreateBook {} -> Left [BookAlreadyCreated]
    ChangeBookSetting setting reason ->
        single BookSettingError BookEvent $
            Settings.changeSetting (not (null (Journal.findPostedEntries ledger))) setting reason book
    WriteFact fact ->
        events BookFactError FactEvent $
            Fact.decide
                (Fact.FactContext (exists . RefObservation) (bookCounterparties state))
                fact
                (bookFacts state)
    WriteJournal journal -> do
        validateJournalReferences state journal
        events BookJournalError JournalEvent (Journal.decide posting journal ledger)
    WriteEvidence evidence ->
        events BookEvidenceError EvidenceEvent $
            Evidence.decide
                (Evidence.EvidenceContext exists adoptedRuleRef (bookCounterparties state))
                evidence
                (bookEvidence state)
    AdoptPolicy policy ->
        events BookPolicyError PolicyEvent $
            Policy.decide (Closing.closedThrough (bookClosings state)) policy (bookPolicies state)
    WriteAssessment assessment ->
        events
            BookAssessmentError
            AssessmentEvent
            (A.decide (assessmentContext state) assessment (bookAssessments state))
    WriteLegalRules adoption ->
        events BookLegalRuleError LegalRuleEvent (LegalRule.decide adoption (bookLegalRules state))
    WriteDecision decision ->
        events BookDecisionError decisionEvent $
            Decision.decide decisionContext decision (bookDecisions state)
    WriteIngestion ingestion ->
        events BookIngestionError ingestionEvent $
            Ingestion.decide ingestionContext ingestion (bookIngestion state)
    WriteReconciliation reconciliation ->
        events BookReconciliationError ReconciliationEvent $
            Reconciliation.decide (reconciliationContext state) reconciliation (bookReconciliation state)
    WriteAsset asset ->
        events BookAssetError assetEvent $
            Asset.decide (Asset.AssetContext decisionContext (bookDecisions state)) asset (bookAssets state)
    WriteAccount account ->
        single BookAccountError AccountEvent (Account.decide (accountUsage state) account chart)
    WriteOffice office ->
        events BookOfficeError OfficeEvent (Office.decide office (bookOffices state))
    WriteCounterparty counterparty ->
        events
            BookCounterpartyError
            CounterpartyEvent
            (Counterparty.decide counterparty (bookCounterparties state))
    WritePeriod period ->
        single BookPeriodError PeriodEvent (Period.decide period (bookYears state))
    WriteClearing clearing ->
        events BookClearingError ClearingEvent $
            Clearing.decide (Correction.clearingContextFor context ledger) clearing (bookClearing state)
    CorrectJournal correction -> do
        result <-
            first
                (map BookCorrectionError)
                (Correction.decideCorrection context correction ledger (bookClearing state))
        pure
            ( map ClearingEvent (Correction.clearingEvents result)
                <> map JournalEvent (Correction.journalEvents result)
            )
    WriteClosing inputs closing -> do
        snapshot <- bookReportContext [] state
        let
            closingContext =
                Closing.ClosingContext
                    (bookYears state)
                    snapshot
                    (flip (readiness inputs) state)
                    (flip bookPoliciesDuring state)
        events BookClosingError closingEvent $
            Closing.decide closingContext closing (bookClosings state) (bookReports state)
    ApproveReport i date ->
        bimap
            (pure . BookReportError)
            (pure . ReportEvent)
            (Report.approveReport i date (bookReports state))
    IssueReport i delivery ->
        bimap
            (pure . BookReportError)
            (pure . ReportEvent)
            (Report.issueReport i delivery (bookReports state))
    FinalizeReport i specification edition ->
        (\case Report.NewReport event -> [ReportEvent event]; Report.ExistingReport _ -> [])
            <$> finalizeBookReport i specification edition state
    AmendReport i edition ->
        (\case Report.NewReport event -> [ReportEvent event]; Report.ExistingReport _ -> [])
            <$> amendBookReport i edition state
    where
        events wrapError wrapEvent = bimap (map wrapError) (map wrapEvent)
        single wrapError wrapEvent = bimap (map wrapError) (pure . wrapEvent)
        exists = flip entityExists state
        adoptedRuleRef i v = LegalRule.ruleRef <$> LegalRule.findAdoptedRule i v (bookLegalRules state)
        chart = bookChart state
        ledger = bookLedger state
        context =
            Correction.CorrectionContext
                chart
                (findBookPeriod state)
                (Period.findFirstDay (bookYears state))
                (bookCounterparties state)
        posting = Correction.postingContextFor context ledger (bookClearing state)
        decisionContext =
            Decision.DecisionContext
                (bookFacts state)
                (bookPolicies state)
                exists
                posting
                ledger
                (A.isConfirmedError (bookAssessments state))
                (bookYears state)
        ingestionContext = Ingestion.IngestionContext (bookEvidence state) (exists . RefAccount) availableFact
        availableFact i = (Fact.factStatus <$> Fact.findFact i (bookFacts state)) == Just Fact.Confirmed


decisionEvent :: Decision.DecisionEffect -> DomainEvent
decisionEvent = \case
    Decision.DecisionChanged event -> DecisionEvent event
    Decision.DecisionJournal event -> JournalEvent event


ingestionEvent :: Ingestion.IngestionEffect -> DomainEvent
ingestionEvent = \case
    Ingestion.IngestionChanged event -> IngestionEvent event
    Ingestion.IngestionEvidence event -> EvidenceEvent event


assetEvent :: Asset.AssetEffect -> DomainEvent
assetEvent = \case
    Asset.AssetChanged event -> AssetEvent event
    Asset.AssetDecisionEffect effect -> decisionEvent effect


closingEvent :: Closing.ClosingEffect -> DomainEvent
closingEvent = \case
    Closing.ClosingChanged event -> ClosingEvent event
    Closing.ClosingReport event -> ReportEvent event
    Closing.ClosingPeriod event -> PeriodEvent event


assessmentContext :: BookState -> A.AssessmentContext
assessmentContext state =
    A.AssessmentContext
        periodFor
        (fmap Policy.versionRef . flip Policy.applicablePolicy (bookPolicies state))
    where
        periodFor ref = do
            date <- case ref of
                RefFact i ->
                    Fact.occurredOn . Fact.dates . Fact.revisionContent . Fact.currentRevision
                        <$> Fact.findFact i (bookFacts state)
                RefDecision i ->
                    Decision.inputEffectiveOn . Decision.decisionInput <$> Decision.findDecision i (bookDecisions state)
                RefJournal i -> Journal.accountingDate <$> Journal.findEntry i (bookLedger state)
                _ -> Nothing
            Period.InPeriod period _ <- pure (findBookPeriod state date)
            let
                closures = filter (containsDayAt date . Closing.closeCoverage) (Closing.allCloses (bookClosings state))
                current =
                    find
                        ( \c -> Closing.closeStatus c == Closing.Active && Closing.closeTarget c == Closing.MonthlyPeriod period
                        )
                        closures
                covers report = case Report.reportRange (Report.finalizedSpec report) of
                    Report.During range -> containsDay range date
                    Report.AsOfDay end -> samePeriod period end || any (elem (Report.finalizedId report) . Closing.closeReports) closures
            pure
                ( A.AffectedPeriod
                    period
                    (Closing.closeId <$> current)
                    [(Report.finalizedId r, stage r) | r <- Report.allReports (bookReports state), covers r]
                )
        containsDayAt = flip containsDay
        samePeriod period date = case findBookPeriod state date of
            Period.InPeriod p _ -> p == period
            Period.NoFiscalYear -> False
        stage r
            | not (null (Report.issuances r)) = A.Issued
            | isJust (Report.approvedOn r) = A.Approved
            | otherwise = A.Finalized


findBookPeriod :: BookState -> Day -> Period.PeriodLookupResult
findBookPeriod state date = Period.findPeriod (Closing.closedPeriods (bookClosings state)) date (bookYears state)


bookPoliciesDuring :: DateRange -> BookState -> [PolicyRef]
bookPoliciesDuring range = map Policy.versionRef . Policy.policyVersionsDuring range . bookPolicies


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


entityExists :: EntityRef -> BookState -> Bool
entityExists ref state = case ref of
    RefEvidence i -> isJust (Evidence.findEvidence i (bookEvidence state))
    RefObservation i -> isJust (Ingestion.findObservation i (bookIngestion state))
    RefFact i -> isJust (Fact.findFact i (bookFacts state))
    RefPolicy i -> isJust (Policy.findPolicyVersion i (bookPolicies state))
    RefAssessment i -> isJust (A.findAssessment i (bookAssessments state))
    RefDecision i -> isJust (Decision.findDecision i (bookDecisions state))
    RefJournal i -> isJust (Journal.findEntry i (bookLedger state))
    RefLine i -> isJust (Journal.findLineById i (bookLedger state))
    RefClearing i -> isJust (Clearing.findClearing i (bookClearing state))
    RefReconciliation i -> isJust (Reconciliation.findReconciliation i (bookReconciliation state))
    RefResource i -> isJust (Asset.findResource i (bookAssets state))
    RefOffice i -> isJust (Office.findOffice i (bookOffices state))
    RefSubaccount i -> any (Map.member i . Account.subaccountsOf) (Account.findAllAccounts (bookChart state))
    RefCounterparty i -> isJust (Counterparty.findCounterparty i (bookCounterparties state))
    RefImport i -> isJust (Ingestion.findImport i (bookIngestion state))
    RefAccount i -> isJust (Account.findAccount i (bookChart state))
    RefClose i -> isJust (Closing.findClose i (bookClosings state))
    RefReport i -> isJust (Report.findReport i (bookReports state))


validatePlannedResources :: BookState -> [DomainEvent] -> Either [BookError] ()
validatePlannedResources state events =
    case [ JournalResourceUnavailable i
         | JournalEvent event <- events
         , entry <- case event of
            Journal.JournalDrafted drafted -> [drafted]
            Journal.JournalDraftEdited edited -> [edited]
            _ -> []
         , line <- Journal.journalLines entry
         , Just i <- [Journal.lineResource line]
         , not (entityExists (RefResource i) state)
         ] of
        [] -> Right ()
        errors -> Left errors


validateJournalReferences :: BookState -> Journal.JournalCommand -> Either [BookError] ()
validateJournalReferences state command = case problems of
    [] -> Right ()
    errors -> Left errors
    where
        problems = case command of
            Journal.CreateDraft _ input ->
                decisionErrors (Journal.diOrigin input)
                    <> resourceErrors (map Journal.liResource (Journal.diLines input))
            Journal.AddLine _ line -> resourceErrors [Journal.liResource line]
            Journal.EditLine _ _ line -> resourceErrors [Journal.liResource line]
            Journal.Post i _ -> maybe [] (decisionErrors . Journal.origin) (Journal.findEntry i (bookLedger state))
            _ -> []
        decisionErrors (Journal.FromDecisions ids) =
            [ JournalDecisionUnavailable i
            | i <- toList ids
            , fmap Decision.decisionStatus (Decision.findDecision i (bookDecisions state))
                /= Just Decision.Confirmed
            ]
        decisionErrors _ = []
        resourceErrors ids = [JournalResourceUnavailable i | Just i <- ids, not (entityExists (RefResource i) state)]


reconciliationContext :: BookState -> Reconciliation.ReconciliationContext
reconciliationContext state = Reconciliation.ReconciliationContext side source (bookLedger state) trace evidence
    where
        side i = do
            account <- Account.findAccount i (bookChart state)
            if Account.reconcilable account && Account.postable account
                then Just (Account.deriveNormalSide account)
                else Nothing
        source i = do
            batch <- Ingestion.findImport i (bookIngestion state)
            let
                coverage = case Ingestion.batchCoverage batch of
                    Just (Ingestion.DeclaredCoverage range) -> Just range
                    Just (Ingestion.InferredCoverage range) -> Just range
                    Nothing -> Nothing
            pure
                ( Reconciliation.StatementSource
                    (Ingestion.batchAccount batch)
                    coverage
                    [ Reconciliation.StatementObservation
                        (Ingestion.observationId observation)
                        (Ingestion.rowDate row)
                        (Ingestion.rowAmount row)
                        (Ingestion.rowBalance row)
                        matched
                    | observation <- Ingestion.findBatchObservations i (bookIngestion state)
                    , Just matched <- [traceable (Ingestion.observationResolution observation)]
                    , let
                        row = Ingestion.observationNormalized observation
                    ]
                )
        traceable (Ingestion.Duplicate _ _) = Nothing
        traceable (Ingestion.Ignored _) = Nothing
        traceable (Ingestion.Identified i _ _) = Just (Just i)
        traceable Ingestion.Unresolved = Just Nothing
        trace i = Decision.confirmedDecisionsForFact i (bookDecisions state)
        evidence i =
            (Evidence.evidenceStatus <$> Evidence.findEvidence i (bookEvidence state)) == Just Evidence.Current


accountUsage :: BookState -> Account.AccountId -> Account.AccountUsage
accountUsage state account = Account.AccountUsage balanceIsZero (any hasRemaining lines')
    where
        ledger = bookLedger state
        balanceIsZero = Map.findWithDefault 0 account (Journal.deriveNetByAccount ledger) == 0
        lines' = concatMap Journal.lineIds (Journal.findActiveEntries ledger)
        hasRemaining line = case Clearing.findOpenItem (bookChart state) ledger line of
            Just item
                | Clearing.itemAccount item == account ->
                    let
                        allocated =
                            sum
                                (map (Clearing.calculateAllocatedOn line) (Clearing.findActiveClearingsOn line (bookClearing state)))
                    in
                        allocated < minor (toMoney (Clearing.originalAmount item))
            _ -> False


applyEvent :: BookState -> DomainEvent -> BookState
applyEvent state = \case
    BookEvent event -> state {identityState = Settings.applyEvent (bookIdentity state) event}
    AccountEvent event -> state {accountState = Account.applyEvent (bookChart state) event}
    PeriodEvent event -> state {periodState = Period.applyEvent (bookYears state) event}
    PolicyEvent event -> state {policyState = Policy.applyEvent (bookPolicies state) event}
    FactEvent event -> state {factState = Fact.applyEvent (bookFacts state) event}
    JournalEvent event -> state {ledgerState = Journal.applyEvent (bookLedger state) event}
    EvidenceEvent event -> state {evidenceState = Evidence.applyEvent (bookEvidence state) event}
    AssessmentEvent event -> state {assessmentState = A.applyEvent (bookAssessments state) event}
    LegalRuleEvent event -> state {legalRuleState = LegalRule.applyEvent (bookLegalRules state) event}
    DecisionEvent event -> state {decisionState = Decision.applyEvent (bookDecisions state) event}
    IngestionEvent event -> state {ingestionState = Ingestion.applyEvent (bookIngestion state) event}
    ClearingEvent event -> state {clearingState = Clearing.applyEvent (bookClearing state) event}
    ReconciliationEvent event -> state {reconciliationState = Reconciliation.applyEvent (bookReconciliation state) event}
    AssetEvent event -> state {assetState = Asset.applyEvent (bookAssets state) event}
    ClosingEvent event -> state {closingState = Closing.applyEvent (bookClosings state) event}
    ReportEvent event -> state {reportState = Report.applyEvent (bookReports state) event}
    OfficeEvent event -> state {officeState = Office.applyEvent (bookOffices state) event}
    CounterpartyEvent event ->
        state {counterpartyState = Counterparty.applyEvent (bookCounterparties state) event}
