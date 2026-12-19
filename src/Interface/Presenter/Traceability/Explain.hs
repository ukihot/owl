{- | 説明系の照会の表示（@owl trace@・@owl graph@・@owl explain@、設計書 11.4・要件定義 17.4〜17.7）。

概要から詳細へ：見出し、関係の木または構成要素、由来の経路、不足している根拠の順に示す。
状態は語で示し、既出ノードと省略件数を明示する（FR-GRP-007・009）。
文言はすべて 'Interface.Catalog.Traceability.Explain' から引く（UX-019）。
-}
module Interface.Presenter.Traceability.Explain
    ( presentTraceTree
    , presentEntityExplanation
    , presentBalanceExplanation
    , presentDecisionExplanation
    , presentFigureExplanation
    , presentItemExplanation
    , presentTraceError
    )
where

import Data.Maybe (maybeToList)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Resolve.Reference
    ( displayAssessmentIn
    , displayClearingIn
    , displayCloseIn
    , displayCounterpartyIn
    , displayDecisionIn
    , displayEntryIn
    , displayEvidenceIn
    , displayFactIn
    , displayImportIn
    , displayLineIn
    , displayObservationIn
    , displayOfficeIn
    , displayReconciliationIn
    , displayReportIn
    , displayResourceIn
    )
import Domain.Book
    ( BookState
    , bookAssessments
    , bookAssets
    , bookClearing
    , bookClosings
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookFacts
    , bookIngestion
    , bookLedger
    , bookOffices
    , bookReconciliation
    , bookReports
    )
import Domain.Shared.Actor (actorNameText)
import Domain.Shared.Id (displayId, displayPolicyRef)
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (reasonToText)
import Domain.Shared.Ref (EntityRef (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Traceability.Explain
import Query.Explanation
import Query.Traceability

import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Reporting.Statement qualified as Report


presentTraceTree :: Language -> BookState -> Text -> TraceTree -> [Text]
presentTraceTree lang state heading tree =
    heading : treeLines 0 tree
    where
        treeLines depth = \case
            TraceNode summary children ->
                (indent depth <> summaryLine lang state summary)
                    : concatMap
                        ( \(edge, child) ->
                            (indent (depth + 1) <> branchText lang <> edgeLine lang state edge)
                                : treeLines (depth + 1) child
                        )
                        children
            SeenAbove ref -> [indent depth <> seenAboveText lang (displayNode state ref)]
            Truncated count -> [indent depth <> truncatedText lang count]
        indent depth = T.concat (replicate depth (indentText lang))


presentEntityExplanation :: Language -> BookState -> EntityExplanation -> [Text]
presentEntityExplanation lang state explanation =
    [explainHeadingText lang, summaryLine lang state (entitySummary explanation)]
        <> relationSection (outgoingHeadingText lang) (entityOutgoing explanation)
        <> relationSection (incomingHeadingText lang) (entityIncoming explanation)
        <> provenanceLines lang state (entityProvenance explanation)
    where
        relationSection heading edges =
            heading
                : if null edges
                    then [indentText lang <> noRelationsText lang]
                    else [indentText lang <> branchText lang <> edgeLine lang state edge | edge <- edges]


presentBalanceExplanation :: Language -> BookState -> BalanceExplanation -> [Text]
presentBalanceExplanation lang state explanation =
    [ explainHeadingText lang
    , T.unwords
        [ balanceAccountCode explanation
        , balanceAccountName explanation
        , labelAmount lang (balanceAmount explanation)
        ]
    ]
        <> maybeToList (fmap (\day -> T.unwords [asOfLabelText lang, T.show day]) (balanceAsOf explanation))
        <> [ T.unwords [debitLabelText lang, amountText (balanceDebitTotal explanation)]
           , T.unwords [creditLabelText lang, amountText (balanceCreditTotal explanation)]
           , contributionsLabelText lang
           ]
        <> [ indentText lang <> branchText lang <> contributionLineText contribution
           | contribution <- balanceContributions explanation
           ]
        <> gapLines lang state (balanceGaps explanation)
    where
        contributionLineText contribution =
            T.unwords $
                [ displayLineIn (bookLedger state) (contributionLine contribution)
                , T.show (contributionDate contribution)
                , amountText (contributionAmount contribution)
                ]
                    <> [ T.unwords [policyLabelText lang, displayPolicyRef policy]
                       | policy <- contributionPolicies contribution
                       ]
                    <> [ T.unwords [recordedInLabelText lang, displayId (txRefId tx)]
                       | Just tx <- [contributionTx contribution]
                       ]


presentDecisionExplanation :: Language -> BookState -> DecisionExplanation -> [Text]
presentDecisionExplanation lang state explanation =
    [ explainHeadingText lang
    , T.unwords
        [ displayDecisionIn (bookDecisions state) (decisionExplanationId explanation)
        , kindLabelText lang
        , decisionKindText lang (decisionExplanationKind explanation)
        , treatmentLabelText lang
        , treatmentText lang (decisionExplanationTreatment explanation)
        ]
    , labelled (reasonLabelText lang) (reasonToText (decisionExplanationReason explanation))
    ]
        <> [ labelled (policyLabelText lang) (displayPolicyRef policy)
           | Just policy <- [decisionExplanationPolicy explanation]
           ]
        <> [ labelled
                (subjectsLabelText lang)
                (T.unwords (map (displayNode state . EntityNode) (decisionExplanationSubjects explanation)))
           , labelled
                (factsLabelText lang)
                ( T.unwords
                    [ displayFactIn (bookFacts state) fact <> revisionSuffix revision
                    | (fact, revision) <- decisionExplanationFacts explanation
                    ]
                )
           ]
        <> [ labelled (basisLabelText lang) (T.unwords [name, value])
           | (name, value) <- decisionExplanationBasisFacts explanation
           ]
        <> [ labelled (estimatesLabelText lang) (estimateLine estimate)
           | estimate <- decisionExplanationEstimates explanation
           ]
        <> [ labelled (calculationLabelText lang) (calculationLine calculation)
           | Just calculation <- [decisionExplanationCalculation explanation]
           ]
        <> [ labelled (actorLabelText lang) (actorNameText (decisionExplanationActor explanation))
           , labelled (decidedOnLabelText lang) (T.show (decisionExplanationDecidedOn explanation))
           , labelled (effectiveOnLabelText lang) (T.show (decisionExplanationEffectiveOn explanation))
           , labelled (statusLabelText lang) (decisionStatusText lang (decisionExplanationStatus explanation))
           , labelled
                (journalsLabelText lang)
                (T.unwords (map (displayEntryIn (bookLedger state)) (decisionExplanationJournals explanation)))
           , labelled
                (evidenceLabelText lang)
                (T.unwords (map (displayEvidenceIn (bookEvidence state)) (decisionExplanationEvidence explanation)))
           ]
        <> [ labelled (recordedInLabelText lang) (displayId (txRefId tx))
           | Just tx <- [decisionExplanationTx explanation]
           ]
        <> gapLines lang state (decisionExplanationGaps explanation)
    where
        revisionSuffix revision = T.concat [indentText lang, T.show revision]


presentFigureExplanation :: Language -> BookState -> FigureExplanation -> [Text]
presentFigureExplanation lang state explanation =
    [ explainHeadingText lang
    , T.unwords
        [ displayNode state (FigureNode (figureExplanationRef explanation))
        , figureExplanationLabel explanation
        , amountText (figureExplanationAmount explanation)
        ]
    , labelled (specLabelText lang) (specLine lang (figureExplanationSpec explanation))
    , labelled
        (policyLabelText lang)
        (T.unwords (map displayPolicyRef (figureExplanationPolicies explanation)))
    , labelled (debitLabelText lang) (amountText (figureExplanationDebit explanation))
    , labelled (creditLabelText lang) (amountText (figureExplanationCredit explanation))
    , contributionsLabelText lang
    ]
        <> [ indentText lang
                <> branchText lang
                <> T.unwords [displayLineIn (bookLedger state) line, amountText amount]
           | (line, amount) <- figureExplanationContributions explanation
           ]
        <> [ labelled (effectsLabelText lang) (amountText (figureExplanationEffectsTotal explanation))
           , labelled (unexplainedLabelText lang) (amountText (figureExplanationUnexplained explanation))
           , labelled (childrenLabelText lang) (T.unwords (figureExplanationChildren explanation))
           ]
        <> gapLines lang state (figureExplanationGaps explanation)


presentItemExplanation :: Language -> BookState -> ItemExplanation -> [Text]
presentItemExplanation lang state explanation =
    [ explainHeadingText lang
    , T.unwords
        [ displayLineIn (bookLedger state) (itemLine explanation)
        , asOfLabelText lang
        , T.show (itemAsOf explanation)
        ]
    , labelled (originalLabelText lang) (amountText (itemOriginal explanation))
    , labelled (settledLabelText lang) (amountText (itemSettled explanation))
    , labelled (remainingLabelText lang) (amountText (itemRemaining explanation))
    ]
        <> [ indentText lang
                <> branchText lang
                <> T.unwords
                    [ displayClearingIn (bookClearing state) (itemSettlementClearing settlement)
                    , displayLineIn (bookLedger state) (itemSettlementCounterpart settlement)
                    , amountText (itemSettlementAmount settlement)
                    , T.show (itemSettlementAppliedOn settlement)
                    ]
           | settlement <- itemSettlements explanation <> itemWithdrawnSettlements explanation
           ]
        <> gapLines lang state (itemGaps explanation)


presentTraceError :: Language -> BookState -> TraceError -> Text
presentTraceError lang state = \case
    UnknownNode ref -> unknownNodeText lang (displayNode state ref)
    InvalidGraphQuery detail -> invalidQueryText lang detail
    InvalidHistory detail -> historyInvalidText lang detail
    NotOpenItem line -> notOpenItemText lang (displayLineIn (bookLedger state) line)


-- 部品 -----------------------------------------------------------------------

labelled :: Text -> Text -> Text
labelled label value = T.unwords [label, value]


amountText :: Money -> Text
amountText money = T.unwords [T.show (currency money), T.show (minor money)]


labelAmount :: Language -> Money -> Text
labelAmount lang money = T.unwords [amountLabelText lang, amountText money]


summaryLine :: Language -> BookState -> NodeSummary -> Text
summaryLine lang state summary =
    T.unwords $
        [ displayNode state (summaryRef summary)
        , kindWord lang (summaryKind summary)
        , summaryLabel summary
        , statusWord lang (summaryStatus summary)
        ]
            <> [amountText amount | Just amount <- [summaryAmount summary]]
            <> [T.show day | Just day <- [summaryDate summary]]
            <> [ T.unwords [recordedInLabelText lang, displayId (txRefId tx)]
               | Just tx <- [summaryRecordedIn summary]
               ]
            <> map (gapWord lang state) (summaryGaps summary)


edgeLine :: Language -> BookState -> Edge -> Text
edgeLine lang state edge =
    T.unwords $
        [ relationWord lang (edgeRelation edge)
        , displayNode state (edgeFrom edge)
        , arrowText lang
        , displayNode state (edgeTo edge)
        ]
            <> [amountText amount | Just amount <- [edgeAmount edge]]
            <> [T.unwords [dateLabelText lang, T.show day] | Just day <- [edgeEffectiveOn edge]]
            <> [T.unwords [reasonLabelText lang, reasonToText reason] | Just reason <- [edgeReason edge]]
            <> [ T.unwords [recordedInLabelText lang, displayId (txRefId tx)]
               | Just tx <- [edgeRecordedIn edge]
               ]
            <> [ T.unwords [endedInLabelText lang, displayId (txRefId tx)]
               | Just tx <- [edgeEndedIn edge]
               ]
            <> [ T.unwords [reasonLabelText lang, reasonToText reason]
               | Just reason <- [edgeEndedReason edge]
               , not (edgeActive edge)
               ]


provenanceLines :: Language -> BookState -> Provenance -> [Text]
provenanceLines lang state result =
    [provenanceHeadingText lang]
        <> [ indentText lang <> branchText lang <> displayNode state ref
           | ref <- provenancePath result
           ]
        <> gapLines lang state (provenanceGaps result)


gapLines :: Language -> BookState -> [Gap] -> [Text]
gapLines lang state gaps =
    gapsHeadingText lang
        : if null gaps
            then [indentText lang <> noGapsText lang]
            else [indentText lang <> branchText lang <> gapWord lang state gap | gap <- gaps]


gapWord :: Language -> BookState -> Gap -> Text
gapWord lang state = \case
    NoDecision -> gapNoDecisionText lang
    NoFact -> gapNoFactText lang
    NoPolicy -> gapNoPolicyText lang
    NoCalculation -> gapNoCalculationText lang
    EvidenceMissing -> gapEvidenceMissingText lang
    EvidenceWaived kind reason -> gapEvidenceWaivedText lang (waiverWord lang kind) (reasonToText reason)
    EvidenceFileMissing -> gapEvidenceFileMissingText lang
    EvidenceFileAltered -> gapEvidenceFileAlteredText lang
    EvidenceNotChecked -> gapEvidenceNotCheckedText lang
    DanglingReferenceGap ref -> gapDanglingText lang (displayNode state ref)
    TxUnknown -> gapTxUnknownText lang
    UnexplainedAmount amount -> gapUnexplainedText lang (amountText amount)


waiverWord :: Language -> Evidence.WaiverKind -> Text
waiverWord lang = \case
    Evidence.NotRequired -> waiverNotRequiredText lang
    Evidence.Unobtainable -> waiverUnobtainableText lang
    Evidence.NotYetObtained -> waiverNotYetObtainedText lang
    Evidence.Lost -> waiverLostText lang
    Evidence.LegalExceptionApplied _ -> waiverLegalExceptionText lang


relationWord :: Language -> RelationKind -> Text
relationWord lang = \case
    EvidencedBy -> relationEvidencedByText lang
    ObservedFrom -> relationObservedFromText lang
    Identifies -> relationIdentifiesText lang
    DuplicateOf -> relationDuplicateOfText lang
    DerivedFrom -> relationDerivedFromText lang
    Recognizes -> relationRecognizesText lang
    Measures -> relationMeasuresText lang
    Settles -> relationSettlesText lang
    Returns -> relationReturnsText lang
    Refunds -> relationRefundsText lang
    RelatedTo -> relationRelatedToText lang
    Modifies -> relationModifiesText lang
    Allocates -> relationAllocatesText lang
    Clears -> relationClearsText lang
    ReconcilesWith -> relationReconcilesWithText lang
    Reverses -> relationReversesText lang
    Corrects -> relationCorrectsText lang
    Supersedes -> relationSupersedesText lang
    ContributesTo -> relationContributesToText lang
    AppliesPolicy -> relationAppliesPolicyText lang
    BelongsTo -> relationBelongsToText lang
    PostsTo -> relationPostsToText lang


kindWord :: Language -> NodeKind -> Text
kindWord lang = \case
    EvidenceNode -> kindEvidenceText lang
    ObservationNode -> kindObservationText lang
    FactNode -> kindFactText lang
    PolicyNode -> kindPolicyText lang
    AssessmentNode -> kindAssessmentText lang
    DecisionNode -> kindDecisionText lang
    JournalNode -> kindJournalText lang
    LineNode -> kindLineText lang
    ClearingNode -> kindClearingText lang
    ReconciliationNode -> kindReconciliationText lang
    ResourceNode -> kindResourceText lang
    ImportNode -> kindImportText lang
    AccountNode -> kindAccountText lang
    CloseNode -> kindCloseText lang
    ReportNode -> kindReportText lang
    FigureNodeKind -> kindFigureText lang
    OfficeNode -> kindOfficeText lang
    CounterpartyNode -> kindCounterpartyText lang
    SubaccountNode -> kindSubaccountText lang


statusWord :: Language -> NodeStatus -> Text
statusWord lang = \case
    NodeActive -> statusActiveText lang
    NodeDraft -> statusDraftText lang
    NodePosted -> statusPostedText lang
    NodeCancelled reason -> T.unwords [statusCancelledText lang, reasonToText reason]
    NodeSuperseded _ reason ->
        T.unwords $ statusSupersededText lang : [reasonToText r | Just r <- [reason]]
    NodeWithdrawn reason -> T.unwords [statusWithdrawnText lang, reasonToText reason]
    NodeRetracted reason -> T.unwords [statusRetractedText lang, reasonToText reason]
    NodeReopened reason -> T.unwords [statusReopenedText lang, reasonToText reason]
    NodeInactive reason -> T.unwords [statusInactiveText lang, reasonToText reason]
    NodeMissing -> statusMissingText lang


-- | 帳簿内で一意になる表示形式（UX-014・015）。
displayNode :: BookState -> NodeRef -> Text
displayNode state = \case
    FigureNode ref ->
        T.unwords
            [ displayReportIn (bookReports state) (figureRefReport ref)
            , figureRefKey ref
            ]
    EntityNode ref -> case ref of
        RefEvidence i -> displayEvidenceIn (bookEvidence state) i
        RefObservation i -> displayObservationIn (bookIngestion state) i
        RefFact i -> displayFactIn (bookFacts state) i
        RefPolicy policy -> displayPolicyRef policy
        RefAssessment i -> displayAssessmentIn (bookAssessments state) i
        RefDecision i -> displayDecisionIn (bookDecisions state) i
        RefJournal i -> displayEntryIn (bookLedger state) i
        RefLine line -> displayLineIn (bookLedger state) line
        RefClearing i -> displayClearingIn (bookClearing state) i
        RefReconciliation i -> displayReconciliationIn (bookReconciliation state) i
        RefResource i -> displayResourceIn (bookAssets state) i
        RefImport i -> displayImportIn (bookIngestion state) i
        RefAccount i -> displayId i
        RefClose i -> displayCloseIn (bookClosings state) i
        RefReport i -> displayReportIn (bookReports state) i
        RefOffice i -> displayOfficeIn (bookOffices state) i
        RefCounterparty i -> displayCounterpartyIn (bookCounterparties state) i
        RefSubaccount i -> displayId i


estimateLine :: Decision.EstimateBasis -> Text
estimateLine estimate =
    T.unwords
        [ Decision.estimateName estimate
        , T.show (Decision.estimateValue estimate)
        , Decision.estimateUnit estimate
        , T.show (Decision.estimateEffectiveOn estimate)
        ]


calculationLine :: Decision.Calculation -> Text
calculationLine calculation =
    T.unwords
        ( Decision.calculationMethod calculation
            : [T.unwords [name, T.show value] | (name, value) <- Decision.calculationInputs calculation]
                <> Decision.calculationSteps calculation
                <> [amountText (Decision.calculationResult calculation)]
        )


specLine :: Language -> Report.ReportSpec -> Text
specLine lang spec =
    T.unwords
        [ reportKindText lang (Report.reportKind spec)
        , reportBasisText lang (Report.reportBasis spec)
        , displayId (Report.reportAt spec)
        ]
