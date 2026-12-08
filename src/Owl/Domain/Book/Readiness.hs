-- | 締めの対象期間に対する業務上の検証（設計書 7）。
module Owl.Domain.Book.Readiness
    ( CheckInputs (..)
    , emptyCheckInputs
    , ReadinessState (..)
    , evaluate
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Data (Data)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Owl.Domain.Period.FiscalYear (PeriodLookupResult)
import Owl.Domain.Shared.Check
import Owl.Domain.Shared.DateRange
import Owl.Domain.Shared.Id (LineId (..))
import Owl.Domain.Shared.Money (minor, toMoney)
import Owl.Domain.Shared.Ref

import Owl.Domain.Assessment qualified as Assessment
import Owl.Domain.Asset qualified as Asset
import Owl.Domain.Book.Account qualified as Account
import Owl.Domain.Clearing qualified as Clearing
import Owl.Domain.Counterparty qualified as Counterparty
import Owl.Domain.Decision qualified as Decision
import Owl.Domain.Evidence qualified as Evidence
import Owl.Domain.Fact qualified as Fact
import Owl.Domain.Ingestion qualified as Ingestion
import Owl.Domain.Ledger.Journal qualified as Journal
import Owl.Domain.Office qualified as Office
import Owl.Domain.Policy qualified as Policy
import Owl.Domain.Reconciliation qualified as Reconciliation


data CheckInputs = CheckInputs
    { evidenceFiles :: Map Evidence.EvidenceId Evidence.FileStatus
    , externalChecks :: [CheckResult]
    }
    deriving stock (Data, Eq, Generic, Show)


emptyCheckInputs :: CheckInputs
emptyCheckInputs = CheckInputs Map.empty []


data ReadinessState = ReadinessState
    { readinessChart :: Account.ChartState
    , readinessLedger :: Journal.LedgerState
    , readinessFacts :: Fact.FactState
    , readinessDecisions :: Decision.DecisionState
    , readinessAssessments :: Assessment.AssessmentState
    , readinessPolicies :: Policy.PolicyState
    , readinessIngestion :: Ingestion.IngestionState
    , readinessEvidence :: Evidence.EvidenceState
    , readinessReconciliation :: Reconciliation.ReconciliationState
    , readinessClearing :: Clearing.ClearingState
    , readinessAssets :: Asset.AssetState
    , readinessPeriodOf :: Day -> PeriodLookupResult
    , readinessReferenceExists :: EntityRef -> Bool
    , readinessRestatedErrors :: [Assessment.AssessmentId]
    -- ^ 修正再表示の版がある過年度誤謬の評価。
    , readinessOffices :: Office.OfficeState
    , readinessCounterparties :: Counterparty.CounterpartyState
    }


evaluate :: CheckInputs -> DateRange -> ReadinessState -> [CheckResult]
evaluate inputs range state =
    integrityChecks range state
        <> externalChecks inputs
        <> [notChecked "CHK-INT-04" | "CHK-INT-04" `notElem` map checkId (externalChecks inputs)]
        <> Evidence.checkEvidence
            (evidenceFiles inputs)
            (requiredEvidence range state)
            (readinessEvidence state)
        <> workflowChecks range state
        <> reconciliationChecks range state
        <> assetChecks range state
        <> changeChecks state
        <> openItemChecks range state
        <> [officeCheck state, masterReferenceCheck state, subaccountCodeCheck state]


checkRefs :: CheckId -> CheckStatus -> Bool -> [EntityRef] -> CheckResult
checkRefs key severity applicable refs
    | applicable = mkCheckResult key severity (map (Finding . pure) refs)
    | otherwise = notApplicable key


inScopeEntries
    :: DateRange
    -> (Journal.LedgerState -> [Journal.JournalEntry])
    -> ReadinessState
    -> [Journal.JournalEntry]
inScopeEntries range select = filter (containsDay range . Journal.accountingDate) . select . readinessLedger


factDate :: Fact.BusinessEvent -> Day
factDate = Fact.occurredOn . Fact.dates . Fact.revisionContent . Fact.currentRevision


integrityChecks :: DateRange -> ReadinessState -> [CheckResult]
integrityChecks range state =
    [ checkRefs
        "CHK-INT-01"
        Error
        hasPosted
        [RefJournal (Journal.entryId entry) | entry <- scoped, not (null (Journal.validateBalance entry))]
    , checkRefs
        "CHK-INT-02"
        Error
        hasPosted
        [ RefLine (LineId (Journal.entryId entry) (Journal.lineNo line))
        | entry <- scoped
        , line <- Journal.journalLines entry
        , not
            (maybe False Account.postable (Account.findAccount (Journal.lineAccount line) (readinessChart state)))
        ]
    , mkCheckResult
        "CHK-INT-03"
        Error
        [Finding refs | refs <- references, not (all (readinessReferenceExists state) refs)]
    , checkRefs
        "CHK-INT-07"
        Error
        (not (Map.null reversals))
        [ RefJournal entry
        | (entry, versions) <- Map.toList reversals
        , length versions /= 1 || not (validReversal entry versions)
        ]
    , checkRefs
        "CHK-INT-08"
        Error
        (not (Map.null keys))
        [RefJournal entry | entries <- Map.elems keys, length entries > 1, entry <- entries]
    ]
    where
        ledger = readinessLedger state
        scoped = inScopeEntries range Journal.findPostedEntries state
        hasPosted = not (null scoped)
        references =
            Evidence.activeEvidenceReferences (readinessEvidence state)
                <> [ RefFact (Fact.factId fact) : map RefObservation observations
                   | fact <- Fact.allFacts (readinessFacts state)
                   , Fact.Observed ids <- [Fact.factOrigin fact]
                   , let
                        observations = foldr (:) [] ids
                   ]
                <> [ [RefFact (Fact.factLinkFrom link), RefFact (Fact.factLinkTo link)]
                   | link <- Fact.activeFactLinks (readinessFacts state)
                   ]
                <> [ RefDecision (Decision.decisionId decision)
                        : foldr (:) [] (Decision.inputSubjects (Decision.decisionInput decision))
                   | decision <- Decision.allDecisions (readinessDecisions state)
                   , Decision.decisionStatus decision == Decision.Confirmed
                   ]
                <> concatMap journalReferences scoped
        journalReferences entry =
            [ [RefLine (LineId (Journal.entryId entry) (Journal.lineNo line)), RefResource resource]
            | line <- Journal.journalLines entry
            , Just resource <- [Journal.lineResource line]
            ]
                <> case Journal.origin entry of
                    Journal.FromDecisions ids -> [RefJournal (Journal.entryId entry) : map RefDecision (foldr (:) [] ids)]
                    Journal.ReversalOf old _ -> [[RefJournal (Journal.entryId entry), RefJournal old]]
                    _ -> []
        keys =
            Map.fromListWith
                (<>)
                [ (key, [Journal.entryId entry])
                | entry <- Journal.findActiveEntries ledger
                , Just key <- [Journal.postingKey entry]
                ]
        reversals =
            Map.fromListWith
                (<>)
                [ (entry, [reversal])
                | reversal <- Journal.findPostedEntries ledger
                , Journal.ReversalOf entry _ <- [Journal.origin reversal]
                ]
        validReversal entry [reversal] = case Journal.findEntry entry ledger of
            Just original ->
                Journal.entryStatus original == Journal.Posted
                    && Journal.entryKind original /= Journal.Reversal
                    && Journal.reversedBy original == Just (Journal.entryId reversal)
                    && Journal.accountingDate reversal >= Journal.accountingDate original
            Nothing -> False
        validReversal _ _ = False


requiredEvidence :: DateRange -> ReadinessState -> [EntityRef]
requiredEvidence range state =
    [ RefFact (Fact.factId fact)
    | fact <- Fact.allFacts (readinessFacts state)
    , Fact.factStatus fact == Fact.Confirmed
    , Fact.Manual _ <- [Fact.factOrigin fact]
    , containsDay range (factDate fact)
    , Policy.requiresManualFactEvidence (rule (factDate fact))
    ]
        <> [ RefJournal (Journal.entryId entry)
           | entry <- inScopeEntries range Journal.findPostedEntries state
           , required entry (rule (Journal.accountingDate entry))
           ]
    where
        rule date =
            Policy.evidenceRule
                ( maybe
                    Policy.defaultPolicyContent
                    Policy.versionContent
                    (Policy.applicablePolicy date (readinessPolicies state))
                )
        required entry policy = case Journal.origin entry of
            Journal.Manual _ -> Policy.requiresManualJournalEvidence policy
            Journal.OpeningBalance -> Policy.requiresOpeningEvidence policy
            _ -> False


workflowChecks :: DateRange -> ReadinessState -> [CheckResult]
workflowChecks range state =
    [ checkRefs
        "CHK-OBS-01"
        Warning
        (not (null observations))
        (map (RefObservation . Ingestion.observationId) outstanding)
    , checkRefs
        "CHK-OBS-02"
        Warning
        (not (null observations))
        [ RefObservation (Ingestion.observationId row)
        | row <- outstanding
        , Just _ <- [Ingestion.observationDuplicateCandidate row]
        ]
    , checkRefs
        "CHK-EVT-01"
        Warning
        (not (null facts))
        [RefFact (Fact.factId fact) | fact <- facts, Fact.factStatus fact == Fact.Draft]
    , checkRefs
        "CHK-DEC-01"
        Warning
        (not (null facts && null decisions))
        ( [ RefFact (Fact.factId fact)
          | fact <- facts
          , Fact.factStatus fact == Fact.Confirmed
          , not (any (covers fact) allDecisions)
          ]
            <> [ RefDecision (Decision.decisionId d) | d <- decisions, Decision.decisionStatus d == Decision.Proposed
               ]
        )
    , checkRefs
        "CHK-DEC-02"
        Warning
        (not (null allDecisions))
        ( nubOrd
            ( [ RefDecision i
              | (i, _) <-
                    Decision.staleDecisions
                        (readinessFacts state)
                        (Assessment.isConfirmedError (readinessAssessments state))
                        (readinessDecisions state)
              ]
                <> superseded
            )
        )
    , checkRefs
        "CHK-JNL-01"
        Error
        True
        (map (RefJournal . Journal.entryId) (inScopeEntries range Journal.findDraftEntries state))
    , checkRefs
        "CHK-POL-01"
        Info
        (not (null decisions))
        [RefDecision (Decision.decisionId d) | d <- decisions, Decision.decisionIsManual d]
    ]
    where
        facts = filter (containsDay range . factDate) (Fact.allFacts (readinessFacts state))
        allDecisions = Decision.allDecisions (readinessDecisions state)
        decisions = filter (containsDay range . Decision.inputEffectiveOn . Decision.decisionInput) allDecisions
        covers fact decision =
            Decision.decisionStatus decision == Decision.Confirmed
                && Map.member (Fact.factId fact) (Decision.decisionBasedOn decision)
        observations =
            filter
                (containsDay range . Ingestion.rowDate . Ingestion.observationNormalized)
                (Ingestion.allObservations (readinessIngestion state))
        outstanding = filter ((== Ingestion.Unresolved) . Ingestion.observationResolution) observations
        superseded =
            [ RefDecision i
            | entry <- Journal.findActiveEntries (readinessLedger state)
            , Journal.accountingDate entry <= rangeEnd range
            , Journal.FromDecisions ids <- [Journal.origin entry]
            , i <- foldr (:) [] ids
            , Just decision <- [Decision.findDecision i (readinessDecisions state)]
            , Decision.Superseded {} <- [Decision.decisionStatus decision]
            ]


reconciliationChecks :: DateRange -> ReadinessState -> [CheckResult]
reconciliationChecks range state =
    [ if null missing
        then checkRefs "CHK-REC-01" NotChecked (not (null accounts)) []
        else checkRefs "CHK-REC-01" NotChecked True (map RefAccount missing)
    , checkRefs
        "CHK-REC-02"
        Warning
        (not (null confirmations))
        [ RefReconciliation (Reconciliation.reconciliationId rec)
        | (rec, result) <- confirmations
        , stillUnexplained rec result
        ]
    , checkRefs
        "CHK-REC-03"
        Warning
        (not (null confirmations))
        [ RefReconciliation (Reconciliation.reconciliationId rec)
        | (rec, _) <- confirmations
        , Reconciliation.reconciliationId rec `elem` stale
        ]
    , checkRefs
        "CHK-REC-04"
        Warning
        (not (null confirmations))
        [ RefReconciliation (Reconciliation.reconciliationId rec)
        | (rec, result) <- confirmations
        , not (null (Reconciliation.coverageGaps result))
        ]
    ]
    where
        active = Reconciliation.activeConfirmations (readinessReconciliation state)
        stale = Reconciliation.staleReconciliations (readinessLedger state) (readinessReconciliation state)
        accounts =
            [ Account.accountId account
            | account <- Account.findAllAccounts (readinessChart state)
            , Account.reconcilable account
            , Account.status account == Account.Active
            ]
        missing =
            [ account
            | account <- accounts
            , not
                ( null
                    ( Reconciliation.uncovered
                        range
                        [ Reconciliation.reconciliationCoverage rec
                        | rec <- active
                        , Reconciliation.reconciliationAccount rec == account
                        ]
                    )
                )
            ]
        confirmations =
            [ (rec, result)
            | rec <- active
            , let
                covered = Reconciliation.reconciliationCoverage rec
            , rangeStart covered <= rangeEnd range
            , rangeStart range <= rangeEnd covered
            , Reconciliation.ReconciliationConfirmedStatus _ result <- [Reconciliation.reconciliationStatus rec]
            ]
        stillUnexplained rec result =
            maybe False ((/= 0) . minor) (Reconciliation.unexplained result)
                || any
                    (\target -> target `notElem` justified)
                    ( map Left (Reconciliation.unmatchedObservations result)
                        <> map Right (Reconciliation.unmatchedLines result)
                    )
            where
                justified = map Reconciliation.justificationTarget (Reconciliation.reconciliationJustifications rec)


{- | 誤謬の評価と重要性の判断から処理を決めず、警告だけを示す（FR-CHG-004）。
期間ではなく帳簿全体の評価を対象とする。
-}
changeChecks :: ReadinessState -> [CheckResult]
changeChecks state =
    [ checkRefs
        "CHK-CHG-01"
        Warning
        applicable
        [ RefAssessment i
        | i <- Assessment.materialPriorPeriodErrors assessments
        , i `notElem` readinessRestatedErrors state
        ]
    , checkRefs
        "CHK-CHG-02"
        Warning
        applicable
        (map RefAssessment (Assessment.priorPeriodErrorsWithoutMateriality assessments))
    ]
    where
        assessments = readinessAssessments state
        applicable = not (null (Assessment.allAssessments assessments))


assetChecks :: DateRange -> ReadinessState -> [CheckResult]
assetChecks range state =
    [ checkRefs
        "CHK-AST-01"
        Warning
        (not (null (Asset.assetValuations assets)))
        ( map
            RefResource
            (Asset.missingDepreciation (readinessPeriodOf state) range (readinessLedger state) assets)
        )
    ]
    where
        assets = readinessAssets state


openItemChecks :: DateRange -> ReadinessState -> [CheckResult]
openItemChecks range state =
    [ checkRefs
        "CHK-INT-06"
        Error
        (not (null items))
        [RefLine line | (line, remaining) <- items, remaining < 0]
    , checkRefs
        "CHK-OPN-01"
        Info
        (not (null items))
        [RefLine line | (line, remaining) <- items, remaining > 0]
    ]
    where
        ledger = readinessLedger state
        cutoff = rangeEnd range
        items =
            [ (lineId, minor (toMoney (Clearing.originalAmount item)) - allocated lineId)
            | entry <- Journal.findActiveEntries ledger
            , Journal.accountingDate entry <= cutoff
            , lineId <- Journal.lineIds entry
            , Just item <- [Clearing.findOpenItem (readinessChart state) ledger lineId]
            ]
        allocated i =
            sum
                [ Clearing.calculateAllocatedOn i clearing
                | clearing <- Clearing.findActiveClearingsOn i (readinessClearing state)
                , Clearing.appliedOn clearing <= cutoff
                ]


-- | 事業所の整合（CHK-MST-01、MS1・MS2）。帳簿全体の状態を対象にし、受信・復元したデータの不整合も検出する。
officeCheck :: ReadinessState -> CheckResult
officeCheck state =
    mkCheckResult
        "CHK-MST-01"
        Error
        (map (Finding . refs) (Office.validateOffices (readinessOffices state)))
    where
        refs = \case
            Office.NoPrimaryOffice -> []
            Office.ManyPrimaryOffices offices -> map RefOffice offices
            Office.ClosedPrimaryOffice office -> [RefOffice office]
            Office.OfficeDatesInverted office -> [RefOffice office]


{- | 記録からマスタへの参照の整合（CHK-MST-02、MS4・MS5・J13）。確定仕訳の明細・事実・証憑が
解決できない取引先を参照していないか、確定仕訳の明細の補助科目がその明細の勘定科目にあるかを見る。
正しい 'decide' の結果だけからは生じないが、受信・復元したデータを検査する。下書きは記録ではないので対象にしない。
-}
masterReferenceCheck :: ReadinessState -> CheckResult
masterReferenceCheck state =
    mkCheckResult "CHK-MST-02" Error (map Finding (lineFindings <> factFindings <> evidenceFindings))
    where
        parties = readinessCounterparties state
        chart = readinessChart state
        unknown c = null (Counterparty.findCounterparty c parties)
        lineFindings =
            [ finding
            | e <- Journal.findPostedEntries (readinessLedger state)
            , l <- Journal.journalLines e
            , let
                at = RefLine (LineId (Journal.entryId e) (Journal.lineNo l))
            , finding <-
                [[at, RefCounterparty c] | Just c <- [Journal.lineCounterparty l], unknown c]
                    <> [ [at, RefSubaccount s]
                       | Just s <- [Journal.lineSubaccount l]
                       , null (Account.findSubaccount (Journal.lineAccount l) s chart)
                       ]
            ]
        factFindings =
            [ [RefFact (Fact.factId f), RefCounterparty c]
            | f <- Fact.allFacts (readinessFacts state)
            , c <-
                nubOrd
                    [c | r <- toList (Fact.factRevisions f), Just c <- [Fact.counterparty (Fact.revisionContent r)]]
            , unknown c
            ]
        evidenceFindings =
            [ [RefEvidence (Evidence.evidenceId e), RefCounterparty c]
            | e <- Evidence.findAllEvidence (readinessEvidence state)
            , Just c <- [Evidence.evidenceCounterparty e]
            , unknown c
            ]


-- | 同じ勘定科目の中の補助科目コードの重複（CHK-MST-03、A8）。無効化した補助科目も含める。
subaccountCodeCheck :: ReadinessState -> CheckResult
subaccountCodeCheck state =
    mkCheckResult
        "CHK-MST-03"
        Error
        [ Finding (map RefSubaccount ids)
        | account <- Account.findAllAccounts (readinessChart state)
        , ids <-
            Map.elems
                ( Map.fromListWith
                    (flip (<>))
                    [ (Account.subaccountCode s, [Account.subaccountId s])
                    | s <- Map.elems (Account.subaccountsOf account)
                    ]
                )
        , length ids > 1
        ]
