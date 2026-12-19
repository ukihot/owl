-- | 帳簿上の各集約を使うコマンドの判断（設計書 4.3、6.1）。状態・再生・文脈・報告は子モジュールに置く。
module Domain.Book
    ( module Domain.Book.Settings
    , module Domain.Book.State
    , module Domain.Book.Replay
    , module Domain.Book.Command
    , preservationContext
    , CheckInputs (..)
    , emptyCheckInputs
    , readiness
    , checkBook
    , finalizeBookReport
    , TxLink (..)
    , txParents
    , TxHeader (..)
    , Lineage (..)
    , isDiverged
    , LineageError (..)
    , linearize
    , decide
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (bimap, first)
import Data.Foldable (toList)
import Data.Maybe (isJust)
import Data.Time.Calendar (Day)

import Domain.Book.Command
import Domain.Book.Context
import Domain.Book.Readiness (CheckInputs (..), emptyCheckInputs)
import Domain.Book.Replay
import Domain.Book.Reporting
import Domain.Book.Settings hiding (applyEvent)
import Domain.Book.StandardChart (standardAccountCommands)
import Domain.Book.State hiding (hasAnyTransaction, hasTransaction, recordTransaction)
import Domain.Book.Transaction
import Domain.Event
import Domain.Shared.Reason (mkReason)
import Domain.Shared.Ref (EntityRef (..))

import Domain.Actor qualified as Actor
import Domain.Assessment qualified as A
import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Book.Settings qualified as Settings
import Domain.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Contract qualified as Contract
import Domain.Correction qualified as Correction
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
import Domain.LegalRule qualified as LegalRule
import Domain.Management qualified as Management
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Master.Office qualified as Office
import Domain.Membership qualified as Membership
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy
import Domain.Preservation qualified as Preservation
import Domain.Reconciliation qualified as Reconciliation
import Domain.Redaction qualified as Redaction
import Domain.Reporting qualified as Report
import Domain.Storage qualified as Storage
import Domain.Tax qualified as Tax
import Domain.Taxpayer qualified as Taxpayer


decide :: BookCommand -> BookState -> Either [BookError] [DomainEvent]
decide command state = case command of
    CreateBook i settings officeId office yearStart yearEnd ids org founder
        | isJust (bookIdentity state) -> Left [BookAlreadyCreated]
        | otherwise ->
            createInitialState state i settings (officeId, office) yearStart yearEnd ids org founder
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
    -> Membership.OrganizationId
    -> Membership.OrganizationFounder
    -> Either [BookError] [DomainEvent]
createInitialState state i settings (officeId, office) start end ids org founder = do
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
        ( created
            : MembershipEvent
                ( Membership.OrganizationCreated
                    org
                    (Membership.founderRootKey founder)
                    (Membership.founderPeer founder)
                    (Membership.founderSigningKey founder)
                    (Membership.founderExchangeKey founder)
                )
            : map OfficeEvent offices
                <> (period : reverse accountEvents)
                <> map PolicyEvent policies
        )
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
    WriteMembership membershipContext membership ->
        events BookMembershipError MembershipEvent $
            Membership.decide membershipContext membership (bookMembership state)
    WriteActor actorContext actorCommand -> case bookActors state of
        Nothing -> Left [ActorRegistryUnavailable]
        Just registry ->
            events BookActorError ActorEvent $
                Actor.decide actorContext actorCommand registry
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
        journalEvents <-
            events BookJournalError JournalEvent (Journal.decide posting journal ledger)
        pure (journalEvents <> withdrawalEvents journal)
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
    WriteJournalTemplate template ->
        events
            BookJournalTemplateError
            JournalTemplateEvent
            (JournalTemplate.decide templateContext template (bookJournalTemplates state))
    ExpandJournalTemplate entry templateId date description amounts reason ->
        expandJournalTemplate entry templateId date description amounts reason
    WriteContract contract ->
        events BookContractError ContractEvent $
            Contract.decide
                ( Contract.ContractContext
                    (\cp -> isJust (Counterparty.findCounterparty cp (bookCounterparties state)))
                )
                contract
                (bookContracts state)
    WritePeriod period ->
        single BookPeriodError PeriodEvent (Period.decide period (bookYears state))
    WriteTaxpayer taxpayer ->
        events BookTaxpayerError TaxpayerEvent $
            Taxpayer.decide (taxpayerContext state) taxpayer (bookTaxpayer state)
    WritePreservation preservation ->
        events BookPreservationError PreservationEvent $
            Preservation.decide (preservationContext state) preservation (bookPreservation state)
    WriteStorage storage ->
        events BookStorageError StorageEvent $
            Storage.decide (storageContext state) storage (bookStorage state)
    WriteTax tax ->
        events BookTaxError TaxEvent $
            Tax.decide (taxContext state) tax (bookTax state)
    Redact redaction -> do
        (redacted, removed) <-
            first (map BookRedactionError) $
                Redaction.decideRedaction (redactionContext state) redaction (bookRedactions state)
        pure (map RedactionEvent redacted <> map StorageEvent removed)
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
                <> map
                    ManagementEvent
                    ( Management.reversalWithdrawalsFor
                        ledger
                        (bookManagement state)
                        [target | Correction.ReverseWithClearings target _ _ _ <- [correction]]
                        ( case correction of
                            Correction.ReverseWithClearings _ _ _ r -> r
                        )
                    )
            )
    WriteManagement managementCommand ->
        events BookManagementError ManagementEvent $
            Management.decide managementContext managementCommand (bookManagement state)
    DraftRecurrence entry occurrence ->
        bimap
            (map BookManagementError)
            (pure . JournalEvent)
            (Management.draftRecurrence managementContext entry occurrence (bookManagement state))
    DraftScheduledReversal entry original today ->
        bimap
            (map BookManagementError)
            (pure . JournalEvent)
            ( Management.draftScheduledReversal
                managementContext
                entry
                original
                today
                (bookManagement state)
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
                (bookManagement state)
                (bookOffices state)
        posting = Correction.postingContextFor context ledger (bookClearing state)
        managementContext =
            Management.ManagementContext
                (bookOffices state)
                ledger
                (bookJournalTemplates state)
                (findBookPeriod state)
        -- MG13：取消・訂正と同じ判断で逆仕訳の予定を取りやめる
        withdrawalEvents = \case
            Journal.Reverse target _ _ r ->
                map
                    ManagementEvent
                    (Management.reversalWithdrawalsFor ledger (bookManagement state) [target] r)
            Journal.Correct _ _ input -> case Journal.diOrigin input of
                Journal.CorrectionOf root r _ ->
                    map
                        ManagementEvent
                        ( Management.reversalWithdrawalsFor
                            ledger
                            (bookManagement state)
                            (Journal.correctionGroup root ledger)
                            r
                        )
                _ -> []
            _ -> []
        templateContext =
            JournalTemplate.JournalTemplateContext chart (bookCounterparties state)
        -- 展開は下書きの記録だけ（MS8）。辞書 ID は下書きに残さない
        expandJournalTemplate entry templateId date description amounts reason =
            case JournalTemplate.findJournalTemplate templateId (bookJournalTemplates state) of
                Nothing ->
                    Left [BookJournalTemplateError (JournalTemplate.JournalTemplateNotFound templateId)]
                Just template -> do
                    draft <-
                        first
                            (map BookJournalTemplateError)
                            ( JournalTemplate.expandTemplate
                                templateContext
                                date
                                description
                                amounts
                                reason
                                template
                            )
                    events
                        BookJournalError
                        JournalEvent
                        (Journal.decide posting (Journal.CreateDraft entry draft) ledger)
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
