{- | 説明系読み取りモデル：残高・判断・表示行・未消込の説明（設計書 6.13.5）。

金額だけでなく根拠を必ず含む：構成要素と寄与額、由来となった記録の識別子、
適用した方針・計算過程、取消・訂正された記録とその理由、記録した Tx。
根拠を辿れない部分は 'Gap' として明示する（FR-TRC-025）。
-}
module Query.Explanation
    ( Contribution (..)
    , BalanceGroupKey (..)
    , BalanceGroup (..)
    , BalanceExplanation (..)
    , explainBalance
    , DecisionExplanation (..)
    , explainDecision
    , FigureExplanation (..)
    , explainFigure
    , ItemSettlement (..)
    , ItemExplanation (..)
    , explainItem
    , EntityExplanation (..)
    , explainEntity
    )
where

import Data.Foldable (toList)
import Data.List (find, nub, sortOn)
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book
    ( bookChart
    , bookClearing
    , bookDecisions
    , bookEvidence
    , bookLedger
    , bookPolicies
    , bookReports
    )
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (LineId (..), PolicyRef)
import Domain.Shared.Money (Currency (JPY), Money (..), minor, toMoney)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability

import Domain.Book.Account qualified as Account
import Domain.Clearing qualified as Clearing
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy
import Domain.Reporting qualified as Report


-- 残高 -----------------------------------------------------------------------

-- | 残高への寄与明細一件と、その由来。
data Contribution = Contribution {
    contributionLine :: LineId
    , contributionEntry :: Journal.EntryId
    , contributionDate :: Day
    , contributionSide :: Account.Side
    , contributionAmount :: Money
    -- ^ 残高の通常側を正とした寄与額
    , contributionOrigin :: Journal.Origin
    , contributionDecisions :: [Decision.DecisionId]
    , contributionFacts :: [Fact.FactId]
    , contributionEvidence :: [Evidence.EvidenceId]
    , contributionPolicies :: [PolicyRef]
    , contributionTx :: Maybe TxRef
    , contributionGaps :: [Gap]
    }
    deriving stock (Eq, Show)


data BalanceGroupKey
    = ByDecisions [Decision.DecisionId]
    | ByManual Reason
    | ByReversal Journal.EntryId Reason
    | ByCorrection Journal.EntryId
    | ByOpening
    | ByRecurrence Journal.EntryId
    | ByScheduledReversal Journal.EntryId
    | ByAllocation Journal.EntryId
    deriving stock (Eq, Ord, Show)


data BalanceGroup = BalanceGroup {
    groupKey :: BalanceGroupKey
    , groupAmount :: Money
    , groupContributions :: [Contribution]
    }
    deriving stock (Eq, Show)


data BalanceExplanation = BalanceExplanation {
    balanceAccount :: Account.AccountId
    , balanceAccountCode :: Text
    , balanceAccountName :: Text
    , balanceAsOf :: Maybe Day
    , balanceAmount :: Money
    -- ^ 通常側を正とした残高（借方合計と貸方合計の差から導出）
    , balanceDebitTotal :: Money
    , balanceCreditTotal :: Money
    , balanceGroups :: [BalanceGroup]
    , balanceContributions :: [Contribution]
    , balancePolicies :: [PolicyRef]
    , balanceGaps :: [Gap]
    }
    deriving stock (Eq, Show)


{- | なぜこの残高か（FR-TRC-021・022、要件定義 17.5）。
確定済み仕訳だけを集計し、取消仕訳と反対仕訳は両方を示して差し引く
（消えたように見せない）。下書きは含めない。
-}
explainBalance
    :: TraceProjection -> Account.AccountId -> Maybe Day -> Either TraceError BalanceExplanation
explainBalance projection accountId asOf =
    case Account.findAccount accountId (bookChart state) of
        Nothing -> Left (UnknownNode (EntityNode (RefAccount accountId)))
        Just account ->
            let
                normal = Account.deriveNormalSide account
                contributions =
                    sortOn (\c -> (contributionDate c, contributionLine c)) $
                        [ contributionOf entry line
                        | entry <- Journal.findPostedEntries (bookLedger state)
                        , maybe True (Journal.accountingDate entry <=) asOf
                        , line <- Journal.journalLines entry
                        , Journal.lineAccount line == accountId
                        ]
                debitTotal =
                    sum
                        [ minor (toMoney (Journal.lineAmount line))
                        | entry <- Journal.findPostedEntries (bookLedger state)
                        , maybe True (Journal.accountingDate entry <=) asOf
                        , line <- Journal.journalLines entry
                        , Journal.lineAccount line == accountId
                        , Journal.lineSide line == Account.Debit
                        ]
                creditTotal =
                    sum
                        [ minor (toMoney (Journal.lineAmount line))
                        | entry <- Journal.findPostedEntries (bookLedger state)
                        , maybe True (Journal.accountingDate entry <=) asOf
                        , line <- Journal.journalLines entry
                        , Journal.lineAccount line == accountId
                        , Journal.lineSide line == Account.Credit
                        ]
                amount =
                    if normal == Account.Debit
                        then debitTotal - creditTotal
                        else creditTotal - debitTotal
                groups =
                    [ BalanceGroup
                        key
                        (Money JPY (sum [minor (contributionAmount c) | c <- members]))
                        members
                    | (key, members) <-
                        Map.toList
                            (Map.fromListWith (flip (<>)) [(groupKeyOf c, [c]) | c <- contributions])
                    ]
            in
                Right
                    BalanceExplanation {
                        balanceAccount = accountId
                        , balanceAccountCode = Account.code account
                        , balanceAccountName = Account.name account
                        , balanceAsOf = asOf
                        , balanceAmount = Money JPY amount
                        , balanceDebitTotal = Money JPY debitTotal
                        , balanceCreditTotal = Money JPY creditTotal
                        , balanceGroups = groups
                        , balanceContributions = contributions
                        , balancePolicies =
                            Set.toList $
                                Set.fromList (concatMap contributionPolicies contributions)
                        , balanceGaps =
                            nub (concatMap contributionGaps contributions)
                        }
    where
        state = projectionState projection
        contributionOf entry line =
            let
                decisions = originDecisions (Journal.origin entry)
                facts = concatMap decisionFacts decisions
                evidence =
                    nub $
                        concatMap (evidenceOf . RefFact) facts
                            <> concatMap (evidenceOf . RefDecision) decisions
                            <> evidenceOf (RefJournal (Journal.entryId entry))
                policies =
                    mapMaybe
                        (\d -> Decision.decisionPolicy =<< Decision.findDecision d (bookDecisions state))
                        decisions
                signed =
                    let
                        value = minor (toMoney (Journal.lineAmount line))
                    in
                        if Journal.lineSide line == normalSideOf (Journal.lineAccount line)
                            then value
                            else negate value
            in
                Contribution {
                    contributionLine =
                        LineId (Journal.entryId entry) (Journal.lineNo line)
                    , contributionEntry = Journal.entryId entry
                    , contributionDate = Journal.accountingDate entry
                    , contributionSide = Journal.lineSide line
                    , contributionAmount = Money JPY signed
                    , contributionOrigin = Journal.origin entry
                    , contributionDecisions = decisions
                    , contributionFacts = facts
                    , contributionEvidence = evidence
                    , contributionPolicies = policies
                    , contributionTx =
                        summaryRecordedIn
                            =<< nodeSummary
                                projection
                                (EntityNode (RefJournal (Journal.entryId entry)))
                    , contributionGaps =
                        [NoDecision | null decisions]
                            <> [EvidenceMissing | null evidence]
                            <> [ TxUnknown
                               | not
                                    ( isJust
                                        (summaryRecordedIn =<< nodeSummary projection (EntityNode (RefJournal (Journal.entryId entry))))
                                    )
                               ]
                    }
        normalSideOf account =
            maybe Account.Debit Account.deriveNormalSide (Account.findAccount account (bookChart state))
        groupKeyOf contribution = case contributionOrigin contribution of
            Journal.FromDecisions decisions -> ByDecisions (toList decisions)
            Journal.Manual reason -> ByManual reason
            Journal.ReversalOf original reason -> ByReversal original reason
            Journal.CorrectionOf original _ _ -> ByCorrection original
            Journal.AdjustmentOf original _ -> ByCorrection original
            Journal.OpeningBalance -> ByOpening
            Journal.FromRecurrence _ -> ByRecurrence (contributionEntry contribution)
            Journal.ScheduledReversalOf original -> ByScheduledReversal original
            Journal.FromAllocation _ _ -> ByAllocation (contributionEntry contribution)
        decisionFacts decision =
            maybe [] (Map.keys . Decision.decisionBasedOn) $
                Decision.findDecision decision (bookDecisions state)
        evidenceOf subject =
            [ Evidence.linkedEvidence link
            | link <- Evidence.findLinksOf subject (bookEvidence state)
            , Evidence.linkStatus link == Evidence.Linked
            ]


originDecisions :: Journal.Origin -> [Decision.DecisionId]
originDecisions = \case
    Journal.FromDecisions decisions -> toList decisions
    Journal.CorrectionOf _ _ decisions -> toList decisions
    Journal.AdjustmentOf _ decisions -> toList decisions
    _ -> []


-- 判断 -----------------------------------------------------------------------

data DecisionExplanation = DecisionExplanation {
    decisionExplanationId :: Decision.DecisionId
    , decisionExplanationKind :: Decision.DecisionKind
    , decisionExplanationTreatment :: Policy.Treatment
    , decisionExplanationReason :: Reason
    , decisionExplanationPolicy :: Maybe PolicyRef
    , decisionExplanationPolicyEffectiveFrom :: Maybe Day
    , decisionExplanationSubjects :: [EntityRef]
    , decisionExplanationFacts :: [(Fact.FactId, Integer)]
    -- ^ 根拠にした事実と、その改訂番号
    , decisionExplanationBasisFacts :: [(Text, Text)]
    , decisionExplanationEstimates :: [Decision.EstimateBasis]
    , decisionExplanationCalculation :: Maybe Decision.Calculation
    , decisionExplanationActor :: Actor
    , decisionExplanationDecidedOn :: Day
    , decisionExplanationEffectiveOn :: Day
    , decisionExplanationStatus :: Decision.DecisionStatus
    , decisionExplanationJournals :: [Journal.EntryId]
    , decisionExplanationEvidence :: [Evidence.EvidenceId]
    , decisionExplanationTx :: Maybe TxRef
    , decisionExplanationGaps :: [Gap]
    }
    deriving stock (Eq, Show)


-- | なぜこの会計処理をしたか（FR-TRC-013 の 7 つの問い、FR-TRC-014）。
explainDecision
    :: TraceProjection -> Decision.DecisionId -> Either TraceError DecisionExplanation
explainDecision projection decisionId =
    case Decision.findDecision decisionId (bookDecisions state) of
        Nothing -> Left (UnknownNode (EntityNode (RefDecision decisionId)))
        Just decision ->
            let
                input = Decision.decisionInput decision
                policy = Decision.decisionPolicy decision
                policyVersion =
                    policy >>= \ref -> Policy.findPolicyVersion ref (bookPolicies state)
                journals =
                    [ entry
                    | edge <- edgesTo projection (EntityNode (RefDecision decisionId))
                    , edgeRelation edge == DerivedFrom
                    , EntityNode (RefJournal entry) <- [edgeFrom edge]
                    ]
                evidence =
                    nub $
                        concatMap
                            evidenceOf
                            (RefDecision decisionId : map RefFact (Map.keys (Decision.decisionBasedOn decision)))
            in
                Right
                    DecisionExplanation {
                        decisionExplanationId = decisionId
                        , decisionExplanationKind = Decision.inputKind input
                        , decisionExplanationTreatment = Decision.inputTreatment input
                        , decisionExplanationReason = Decision.decisionReason decision
                        , decisionExplanationPolicy = policy
                        , decisionExplanationPolicyEffectiveFrom =
                            Policy.versionEffectiveFrom <$> policyVersion
                        , decisionExplanationSubjects = toList (Decision.inputSubjects input)
                        , decisionExplanationFacts = Map.toList (Decision.decisionBasedOn decision)
                        , decisionExplanationBasisFacts = Decision.decisionBasisFacts decision
                        , decisionExplanationEstimates = Decision.inputEstimates input
                        , decisionExplanationCalculation = Decision.inputCalculation input
                        , decisionExplanationActor = Decision.inputActor input
                        , decisionExplanationDecidedOn = Decision.inputDecidedOn input
                        , decisionExplanationEffectiveOn = Decision.inputEffectiveOn input
                        , decisionExplanationStatus = Decision.decisionStatus decision
                        , decisionExplanationJournals = journals
                        , decisionExplanationEvidence = evidence
                        , decisionExplanationTx =
                            summaryRecordedIn
                                =<< nodeSummary projection (EntityNode (RefDecision decisionId))
                        , decisionExplanationGaps =
                            maybe [] summaryGaps $
                                nodeSummary projection (EntityNode (RefDecision decisionId))
                        }
    where
        state = projectionState projection
        evidenceOf subject =
            [ Evidence.linkedEvidence link
            | link <- Evidence.findLinksOf subject (bookEvidence state)
            , Evidence.linkStatus link == Evidence.Linked
            ]


-- 表示行 ---------------------------------------------------------------------

data FigureExplanation = FigureExplanation {
    figureExplanationRef :: FigureRef
    , figureExplanationLabel :: Text
    , figureExplanationAmount :: Money
    , figureExplanationDebit :: Money
    , figureExplanationCredit :: Money
    , figureExplanationSpec :: Report.ReportSpec
    , figureExplanationPolicies :: [PolicyRef]
    , figureExplanationContributions :: [(LineId, Money)]
    , figureExplanationContributionsTotal :: Money
    , figureExplanationEffects :: [(Decision.DecisionId, Money)]
    , figureExplanationEffectsTotal :: Money
    , figureExplanationUnexplained :: Money
    , figureExplanationChildren :: [Text]
    , figureExplanationGaps :: [Gap]
    }
    deriving stock (Eq, Show)


{- | 財務諸表の表示行はどう集計されたか（FR-TRC-020〜023）。
寄与額と期間別影響額で説明できない部分は 'UnexplainedAmount' として明示する。
-}
explainFigure :: TraceProjection -> FigureRef -> Either TraceError FigureExplanation
explainFigure projection ref =
    case find (\r -> Report.finalizedId r == figureRefReport ref) (Report.allReports (bookReports state)) of
        Nothing -> Left (UnknownNode (EntityNode (RefReport (figureRefReport ref))))
        Just report ->
            case find
                (\f -> Report.figureKey f == figureRefKey ref)
                (flatten (Report.statementFigures (Report.finalizedStatement report))) of
                Nothing -> Left (UnknownNode (FigureNode ref))
                Just figure ->
                    let
                        contributionsTotal =
                            sum [minor amount | (_, amount) <- Report.figureContributions figure]
                        effectsTotal =
                            sum [minor amount | (_, amount) <- Report.figureEffects figure]
                        unexplained =
                            minor (Report.figureAmount figure) - contributionsTotal - effectsTotal
                    in
                        Right
                            FigureExplanation {
                                figureExplanationRef = ref
                                , figureExplanationLabel = Report.figureLabel figure
                                , figureExplanationAmount = Report.figureAmount figure
                                , figureExplanationDebit = Report.figureDebit figure
                                , figureExplanationCredit = Report.figureCredit figure
                                , figureExplanationSpec =
                                    Report.statementSpec (Report.finalizedStatement report)
                                , figureExplanationPolicies =
                                    Report.statementPolicies (Report.finalizedStatement report)
                                , figureExplanationContributions = Report.figureContributions figure
                                , figureExplanationContributionsTotal = Money JPY contributionsTotal
                                , figureExplanationEffects = Report.figureEffects figure
                                , figureExplanationEffectsTotal = Money JPY effectsTotal
                                , figureExplanationUnexplained = Money JPY unexplained
                                , figureExplanationChildren =
                                    map Report.figureKey (Report.figureChildren figure)
                                , figureExplanationGaps =
                                    [UnexplainedAmount (Money JPY unexplained) | unexplained /= 0]
                                }
    where
        state = projectionState projection
        flatten = concatMap (\f -> f : flatten (Report.figureChildren f))


-- 未消込明細 -----------------------------------------------------------------

data ItemSettlement = ItemSettlement {
    itemSettlementClearing :: Clearing.ClearingId
    , itemSettlementCounterpart :: LineId
    , itemSettlementAmount :: Money
    , itemSettlementAppliedOn :: Day
    , itemSettlementWithdrawal :: Maybe (Reason, Maybe Clearing.ClearingId)
    -- ^ 取り消された充当の理由と、訂正で置き換えた消込
    }
    deriving stock (Eq, Show)


data ItemExplanation = ItemExplanation {
    itemLine :: LineId
    , itemAccount :: Account.AccountId
    , itemAsOf :: Day
    , itemOriginal :: Money
    , itemSettled :: Money
    , itemRemaining :: Money
    , itemSettlements :: [ItemSettlement]
    , itemWithdrawnSettlements :: [ItemSettlement]
    , itemSourceEntry :: Journal.EntryId
    , itemSourceOrigin :: Journal.Origin
    , itemGaps :: [Gap]
    }
    deriving stock (Eq, Show)


{- | 未消込明細：当初・充当・残額（FR-TRC-012）。
指定日までに適用された消込だけを数え、後日の消込・取消を過去にあったように見せない
（FR-GRP-010）。取消された充当は理由とともに分けて示す。
-}
explainItem :: TraceProjection -> LineId -> Day -> Either TraceError ItemExplanation
explainItem projection line asOf =
    case Journal.findLineById line (bookLedger state) of
        Nothing -> Left (UnknownNode (EntityNode (RefLine line)))
        Just (entry, journalLine)
            | not (isOpenItem entry journalLine) -> Left (NotOpenItem line)
            | otherwise ->
                let
                    original = minor (toMoney (Journal.lineAmount journalLine))
                    touching =
                        sortOn (\s -> (itemSettlementAppliedOn s, itemSettlementClearing s)) $
                            [ ItemSettlement
                                (Clearing.clearingId clearing)
                                counterpart
                                (toMoney (Clearing.allocatedAmount allocation))
                                (Clearing.appliedOn clearing)
                                (withdrawalOf clearing)
                            | clearing <- Clearing.findAllClearings (bookClearing state)
                            , Clearing.appliedOn clearing <= asOf
                            , allocation <- Clearing.allocationList clearing
                            , Just counterpart <- [counterpartOf allocation]
                            ]
                    active = [s | s <- touching, itemSettlementWithdrawal s == Nothing]
                    withdrawn = [s | s <- touching, isJust (itemSettlementWithdrawal s)]
                    settled = sum [minor (itemSettlementAmount s) | s <- active]
                in
                    Right
                        ItemExplanation {
                            itemLine = line
                            , itemAccount = Journal.lineAccount journalLine
                            , itemAsOf = asOf
                            , itemOriginal = Money JPY original
                            , itemSettled = Money JPY settled
                            , itemRemaining = Money JPY (original - settled)
                            , itemSettlements = active
                            , itemWithdrawnSettlements = withdrawn
                            , itemSourceEntry = Journal.entryId entry
                            , itemSourceOrigin = Journal.origin entry
                            , itemGaps =
                                provenanceGaps $
                                    provenance projection (EntityNode (RefJournal (Journal.entryId entry)))
                            }
    where
        state = projectionState projection
        isOpenItem entry journalLine =
            Journal.entryStatus entry == Journal.Posted
                && Journal.entryKind entry /= Journal.Reversal
                && Journal.accountingDate entry <= asOf
                && maybe
                    False
                    Account.openItem
                    (Account.findAccount (Journal.lineAccount journalLine) (bookChart state))
                && maybe
                    True
                    ( \reversal -> maybe True ((> asOf) . Journal.accountingDate) (Journal.findEntry reversal (bookLedger state))
                    )
                    (Journal.reversedBy entry)
        counterpartOf allocation
            | Clearing.origination allocation == line = Just (Clearing.resolution allocation)
            | Clearing.resolution allocation == line = Just (Clearing.origination allocation)
            | otherwise = Nothing
        withdrawalOf clearing = case Clearing.clearingStatus clearing of
            Clearing.Active -> Nothing
            Clearing.Cancelled reason ->
                Just
                    ( reason
                    , listToMaybe'
                        [ Clearing.clearingId successor
                        | successor <- Clearing.findAllClearings (bookClearing state)
                        , Clearing.replaces successor == Just (Clearing.clearingId clearing)
                        ]
                    )
        listToMaybe' = \case
            x : _ -> Just x
            [] -> Nothing


-- 任意の記録 -----------------------------------------------------------------

data EntityExplanation = EntityExplanation {
    entitySummary :: NodeSummary
    , entityOutgoing :: [Edge]
    , entityIncoming :: [Edge]
    , entityProvenance :: Provenance
    , entityProblems :: [TraceProblem]
    }
    deriving stock (Eq, Show)


-- | 任意の記録の要約・関係・由来（@owl explain <ID>@ の中核）。
explainEntity :: TraceProjection -> NodeRef -> Either TraceError EntityExplanation
explainEntity projection ref =
    case nodeSummary projection ref of
        Nothing -> Left (UnknownNode ref)
        Just summary ->
            Right
                EntityExplanation {
                    entitySummary = summary
                    , entityOutgoing = edgesFrom projection ref
                    , entityIncoming = edgesTo projection ref
                    , entityProvenance = provenance projection ref
                    , entityProblems =
                        [ problem
                        | problem <- traceProblems projection
                        , problemTouches ref problem
                        ]
                    }
    where
        problemTouches target = \case
            DanglingReference edge -> edgeFrom edge == target || edgeTo edge == target
            SelfReference edge -> edgeFrom edge == target
            CyclicRelation _ nodes -> target `elem` nodes
