{-# LANGUAGE TemplateHaskell #-}

{- | 文言：説明系の照会（@owl trace@・@owl graph@・@owl explain@、設計書 6.13・11.2）。
文言の正本は @messages/traceability/explain/@ の JSON 定義。
-}
module Interface.Catalog.Traceability.Explain
    ( traceHeadingText
    , graphHeadingText
    , explainHeadingText
    , provenanceHeadingText
    , gapsHeadingText
    , outgoingHeadingText
    , incomingHeadingText
    , noGapsText
    , noRelationsText
    , seenAboveText
    , truncatedText
    , arrowText
    , indentText
    , branchText
    , amountLabelText
    , dateLabelText
    , statusLabelText
    , recordedInLabelText
    , endedInLabelText
    , reasonLabelText
    , policyLabelText
    , calculationLabelText
    , actorLabelText
    , decidedOnLabelText
    , effectiveOnLabelText
    , subjectsLabelText
    , factsLabelText
    , journalsLabelText
    , evidenceLabelText
    , contributionsLabelText
    , debitLabelText
    , creditLabelText
    , balanceLabelText
    , unexplainedLabelText
    , originalLabelText
    , settledLabelText
    , remainingLabelText
    , asOfLabelText
    , effectsLabelText
    , childrenLabelText
    , specLabelText
    , kindLabelText
    , treatmentLabelText
    , basisLabelText
    , estimatesLabelText
    , noBookText
    , unknownReferenceText
    , ambiguousReferenceText
    , malformedReferenceText
    , invalidQueryText
    , notOpenItemText
    , unknownNodeText
    , historyInvalidText
    , relationEvidencedByText
    , relationObservedFromText
    , relationIdentifiesText
    , relationDuplicateOfText
    , relationDerivedFromText
    , relationRecognizesText
    , relationMeasuresText
    , relationSettlesText
    , relationReturnsText
    , relationRefundsText
    , relationRelatedToText
    , relationModifiesText
    , relationAllocatesText
    , relationClearsText
    , relationReconcilesWithText
    , relationReversesText
    , relationCorrectsText
    , relationSupersedesText
    , relationContributesToText
    , relationAppliesPolicyText
    , relationBelongsToText
    , relationPostsToText
    , kindEvidenceText
    , kindObservationText
    , kindFactText
    , kindPolicyText
    , kindAssessmentText
    , kindDecisionText
    , kindJournalText
    , kindLineText
    , kindClearingText
    , kindReconciliationText
    , kindResourceText
    , kindImportText
    , kindAccountText
    , kindCloseText
    , kindReportText
    , kindFigureText
    , kindOfficeText
    , kindCounterpartyText
    , kindSubaccountText
    , statusActiveText
    , statusDraftText
    , statusPostedText
    , statusCancelledText
    , statusSupersededText
    , statusWithdrawnText
    , statusRetractedText
    , statusReopenedText
    , statusInactiveText
    , statusMissingText
    , gapNoDecisionText
    , gapNoFactText
    , gapNoPolicyText
    , gapNoCalculationText
    , gapEvidenceMissingText
    , gapEvidenceWaivedText
    , gapEvidenceFileMissingText
    , gapEvidenceFileAlteredText
    , gapEvidenceNotCheckedText
    , gapDanglingText
    , decisionKindText
    , treatmentText
    , decisionStatusText
    , reportKindText
    , reportBasisText
    , gapTxUnknownText
    , gapUnexplainedText
    , waiverNotRequiredText
    , waiverUnobtainableText
    , waiverNotYetObtainedText
    , waiverLostText
    , waiverLegalExceptionText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Domain.Decision (DecisionKind (..), DecisionStatus (..))
import Domain.Policy (Treatment (..))
import Domain.Reporting.Statement (ReportBasis (..), ReportKind (..))
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/traceability/explain"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


traceHeadingText :: Language -> Text
traceHeadingText lang = traceHeading (localeOf lang)


graphHeadingText :: Language -> Text
graphHeadingText lang = graphHeading (localeOf lang)


explainHeadingText :: Language -> Text
explainHeadingText lang = explainHeading (localeOf lang)


provenanceHeadingText :: Language -> Text
provenanceHeadingText lang = provenanceHeading (localeOf lang)


gapsHeadingText :: Language -> Text
gapsHeadingText lang = gapsHeading (localeOf lang)


outgoingHeadingText :: Language -> Text
outgoingHeadingText lang = outgoingHeading (localeOf lang)


incomingHeadingText :: Language -> Text
incomingHeadingText lang = incomingHeading (localeOf lang)


noGapsText :: Language -> Text
noGapsText lang = noGaps (localeOf lang)


noRelationsText :: Language -> Text
noRelationsText lang = noRelations (localeOf lang)


seenAboveText :: Language -> Text -> Text
seenAboveText lang ref = seenAbove (localeOf lang) ref


truncatedText :: Language -> Int -> Text
truncatedText lang count = truncated (localeOf lang) count


arrowText :: Language -> Text
arrowText lang = arrow (localeOf lang)


indentText :: Language -> Text
indentText lang = indent (localeOf lang)


branchText :: Language -> Text
branchText lang = branch (localeOf lang)


amountLabelText :: Language -> Text
amountLabelText lang = amountLabel (localeOf lang)


dateLabelText :: Language -> Text
dateLabelText lang = dateLabel (localeOf lang)


statusLabelText :: Language -> Text
statusLabelText lang = statusLabel (localeOf lang)


recordedInLabelText :: Language -> Text
recordedInLabelText lang = recordedInLabel (localeOf lang)


endedInLabelText :: Language -> Text
endedInLabelText lang = endedInLabel (localeOf lang)


reasonLabelText :: Language -> Text
reasonLabelText lang = reasonLabel (localeOf lang)


policyLabelText :: Language -> Text
policyLabelText lang = policyLabel (localeOf lang)


calculationLabelText :: Language -> Text
calculationLabelText lang = calculationLabel (localeOf lang)


actorLabelText :: Language -> Text
actorLabelText lang = actorLabel (localeOf lang)


decidedOnLabelText :: Language -> Text
decidedOnLabelText lang = decidedOnLabel (localeOf lang)


effectiveOnLabelText :: Language -> Text
effectiveOnLabelText lang = effectiveOnLabel (localeOf lang)


subjectsLabelText :: Language -> Text
subjectsLabelText lang = subjectsLabel (localeOf lang)


factsLabelText :: Language -> Text
factsLabelText lang = factsLabel (localeOf lang)


journalsLabelText :: Language -> Text
journalsLabelText lang = journalsLabel (localeOf lang)


evidenceLabelText :: Language -> Text
evidenceLabelText lang = evidenceLabel (localeOf lang)


contributionsLabelText :: Language -> Text
contributionsLabelText lang = contributionsLabel (localeOf lang)


debitLabelText :: Language -> Text
debitLabelText lang = debitLabel (localeOf lang)


creditLabelText :: Language -> Text
creditLabelText lang = creditLabel (localeOf lang)


balanceLabelText :: Language -> Text
balanceLabelText lang = balanceLabel (localeOf lang)


unexplainedLabelText :: Language -> Text
unexplainedLabelText lang = unexplainedLabel (localeOf lang)


originalLabelText :: Language -> Text
originalLabelText lang = originalLabel (localeOf lang)


settledLabelText :: Language -> Text
settledLabelText lang = settledLabel (localeOf lang)


remainingLabelText :: Language -> Text
remainingLabelText lang = remainingLabel (localeOf lang)


asOfLabelText :: Language -> Text
asOfLabelText lang = asOfLabel (localeOf lang)


effectsLabelText :: Language -> Text
effectsLabelText lang = effectsLabel (localeOf lang)


childrenLabelText :: Language -> Text
childrenLabelText lang = childrenLabel (localeOf lang)


specLabelText :: Language -> Text
specLabelText lang = specLabel (localeOf lang)


kindLabelText :: Language -> Text
kindLabelText lang = kindLabel (localeOf lang)


treatmentLabelText :: Language -> Text
treatmentLabelText lang = treatmentLabel (localeOf lang)


basisLabelText :: Language -> Text
basisLabelText lang = basisLabel (localeOf lang)


estimatesLabelText :: Language -> Text
estimatesLabelText lang = estimatesLabel (localeOf lang)


noBookText :: Language -> Text
noBookText lang = noBook (localeOf lang)


unknownReferenceText :: Language -> Text -> Text
unknownReferenceText lang reference = unknownReference (localeOf lang) reference


ambiguousReferenceText :: Language -> Text -> Text -> Text
ambiguousReferenceText lang reference candidates = ambiguousReference (localeOf lang) reference candidates


malformedReferenceText :: Language -> Text -> Text
malformedReferenceText lang reference = malformedReference (localeOf lang) reference


invalidQueryText :: Language -> Text -> Text
invalidQueryText lang detail = invalidQuery (localeOf lang) detail


notOpenItemText :: Language -> Text -> Text
notOpenItemText lang reference = notOpenItem (localeOf lang) reference


unknownNodeText :: Language -> Text -> Text
unknownNodeText lang reference = unknownNode (localeOf lang) reference


historyInvalidText :: Language -> Text -> Text
historyInvalidText lang detail = historyInvalid (localeOf lang) detail


relationEvidencedByText :: Language -> Text
relationEvidencedByText lang = relationEvidencedBy (localeOf lang)


relationObservedFromText :: Language -> Text
relationObservedFromText lang = relationObservedFrom (localeOf lang)


relationIdentifiesText :: Language -> Text
relationIdentifiesText lang = relationIdentifies (localeOf lang)


relationDuplicateOfText :: Language -> Text
relationDuplicateOfText lang = relationDuplicateOf (localeOf lang)


relationDerivedFromText :: Language -> Text
relationDerivedFromText lang = relationDerivedFrom (localeOf lang)


relationRecognizesText :: Language -> Text
relationRecognizesText lang = relationRecognizes (localeOf lang)


relationMeasuresText :: Language -> Text
relationMeasuresText lang = relationMeasures (localeOf lang)


relationSettlesText :: Language -> Text
relationSettlesText lang = relationSettles (localeOf lang)


relationReturnsText :: Language -> Text
relationReturnsText lang = relationReturns (localeOf lang)


relationRefundsText :: Language -> Text
relationRefundsText lang = relationRefunds (localeOf lang)


relationRelatedToText :: Language -> Text
relationRelatedToText lang = relationRelatedTo (localeOf lang)


relationModifiesText :: Language -> Text
relationModifiesText lang = relationModifies (localeOf lang)


relationAllocatesText :: Language -> Text
relationAllocatesText lang = relationAllocates (localeOf lang)


relationClearsText :: Language -> Text
relationClearsText lang = relationClears (localeOf lang)


relationReconcilesWithText :: Language -> Text
relationReconcilesWithText lang = relationReconcilesWith (localeOf lang)


relationReversesText :: Language -> Text
relationReversesText lang = relationReverses (localeOf lang)


relationCorrectsText :: Language -> Text
relationCorrectsText lang = relationCorrects (localeOf lang)


relationSupersedesText :: Language -> Text
relationSupersedesText lang = relationSupersedes (localeOf lang)


relationContributesToText :: Language -> Text
relationContributesToText lang = relationContributesTo (localeOf lang)


relationAppliesPolicyText :: Language -> Text
relationAppliesPolicyText lang = relationAppliesPolicy (localeOf lang)


relationBelongsToText :: Language -> Text
relationBelongsToText lang = relationBelongsTo (localeOf lang)


relationPostsToText :: Language -> Text
relationPostsToText lang = relationPostsTo (localeOf lang)


kindEvidenceText :: Language -> Text
kindEvidenceText lang = kindEvidence (localeOf lang)


kindObservationText :: Language -> Text
kindObservationText lang = kindObservation (localeOf lang)


kindFactText :: Language -> Text
kindFactText lang = kindFact (localeOf lang)


kindPolicyText :: Language -> Text
kindPolicyText lang = kindPolicy (localeOf lang)


kindAssessmentText :: Language -> Text
kindAssessmentText lang = kindAssessment (localeOf lang)


kindDecisionText :: Language -> Text
kindDecisionText lang = kindDecision (localeOf lang)


kindJournalText :: Language -> Text
kindJournalText lang = kindJournal (localeOf lang)


kindLineText :: Language -> Text
kindLineText lang = kindLine (localeOf lang)


kindClearingText :: Language -> Text
kindClearingText lang = kindClearing (localeOf lang)


kindReconciliationText :: Language -> Text
kindReconciliationText lang = kindReconciliation (localeOf lang)


kindResourceText :: Language -> Text
kindResourceText lang = kindResource (localeOf lang)


kindImportText :: Language -> Text
kindImportText lang = kindImport (localeOf lang)


kindAccountText :: Language -> Text
kindAccountText lang = kindAccount (localeOf lang)


kindCloseText :: Language -> Text
kindCloseText lang = kindClose (localeOf lang)


kindReportText :: Language -> Text
kindReportText lang = kindReport (localeOf lang)


kindFigureText :: Language -> Text
kindFigureText lang = kindFigure (localeOf lang)


kindOfficeText :: Language -> Text
kindOfficeText lang = kindOffice (localeOf lang)


kindCounterpartyText :: Language -> Text
kindCounterpartyText lang = kindCounterparty (localeOf lang)


kindSubaccountText :: Language -> Text
kindSubaccountText lang = kindSubaccount (localeOf lang)


statusActiveText :: Language -> Text
statusActiveText lang = statusActive (localeOf lang)


statusDraftText :: Language -> Text
statusDraftText lang = statusDraft (localeOf lang)


statusPostedText :: Language -> Text
statusPostedText lang = statusPosted (localeOf lang)


statusCancelledText :: Language -> Text
statusCancelledText lang = statusCancelled (localeOf lang)


statusSupersededText :: Language -> Text
statusSupersededText lang = statusSuperseded (localeOf lang)


statusWithdrawnText :: Language -> Text
statusWithdrawnText lang = statusWithdrawn (localeOf lang)


statusRetractedText :: Language -> Text
statusRetractedText lang = statusRetracted (localeOf lang)


statusReopenedText :: Language -> Text
statusReopenedText lang = statusReopened (localeOf lang)


statusInactiveText :: Language -> Text
statusInactiveText lang = statusInactive (localeOf lang)


statusMissingText :: Language -> Text
statusMissingText lang = statusMissing (localeOf lang)


gapNoDecisionText :: Language -> Text
gapNoDecisionText lang = gapNoDecision (localeOf lang)


gapNoFactText :: Language -> Text
gapNoFactText lang = gapNoFact (localeOf lang)


gapNoPolicyText :: Language -> Text
gapNoPolicyText lang = gapNoPolicy (localeOf lang)


gapNoCalculationText :: Language -> Text
gapNoCalculationText lang = gapNoCalculation (localeOf lang)


gapEvidenceMissingText :: Language -> Text
gapEvidenceMissingText lang = gapEvidenceMissing (localeOf lang)


gapEvidenceWaivedText :: Language -> Text -> Text -> Text
gapEvidenceWaivedText lang kind reason = gapEvidenceWaived (localeOf lang) kind reason


gapEvidenceFileMissingText :: Language -> Text
gapEvidenceFileMissingText lang = gapEvidenceFileMissing (localeOf lang)


gapEvidenceFileAlteredText :: Language -> Text
gapEvidenceFileAlteredText lang = gapEvidenceFileAltered (localeOf lang)


gapEvidenceNotCheckedText :: Language -> Text
gapEvidenceNotCheckedText lang = gapEvidenceNotChecked (localeOf lang)


gapDanglingText :: Language -> Text -> Text
gapDanglingText lang ref = gapDangling (localeOf lang) ref


gapTxUnknownText :: Language -> Text
gapTxUnknownText lang = gapTxUnknown (localeOf lang)


gapUnexplainedText :: Language -> Text -> Text
gapUnexplainedText lang amount = gapUnexplained (localeOf lang) amount


waiverNotRequiredText :: Language -> Text
waiverNotRequiredText lang = waiverNotRequired (localeOf lang)


waiverUnobtainableText :: Language -> Text
waiverUnobtainableText lang = waiverUnobtainable (localeOf lang)


waiverNotYetObtainedText :: Language -> Text
waiverNotYetObtainedText lang = waiverNotYetObtained (localeOf lang)


waiverLostText :: Language -> Text
waiverLostText lang = waiverLost (localeOf lang)


waiverLegalExceptionText :: Language -> Text
waiverLegalExceptionText lang = waiverLegalException (localeOf lang)


decisionKindText :: Language -> DecisionKind -> Text
decisionKindText lang = \case
    Recognition -> decisionRecognition loc
    NonRecognition -> decisionNonRecognition loc
    Measurement -> decisionMeasurement loc
    Classification -> decisionClassification loc
    Estimate -> decisionEstimate loc
    Settlement -> decisionSettlement loc
    where
        loc = localeOf lang


treatmentText :: Language -> Treatment -> Text
treatmentText lang = \case
    Expense -> treatmentExpense loc
    CapitalizePPE -> treatmentCapitalize loc
    RecognizePayable -> treatmentPayable loc
    RecognizeReceivable -> treatmentReceivable loc
    RecognizeRevenue -> treatmentRevenue loc
    SettleOpenItem -> treatmentSettle loc
    TransferFunds -> treatmentTransfer loc
    OwnerEquity -> treatmentOwnerEquity loc
    Borrow -> treatmentBorrow loc
    Repay -> treatmentRepay loc
    NoEntry -> treatmentNoEntry loc
    Depreciate -> treatmentDepreciate loc
    Dispose -> treatmentDispose loc
    OtherTreatment detail -> treatmentOther loc detail
    where
        loc = localeOf lang


decisionStatusText :: Language -> DecisionStatus -> Text
decisionStatusText lang = \case
    Proposed -> decisionProposed loc
    Confirmed -> decisionConfirmed loc
    Superseded _ _ -> decisionSuperseded loc
    Withdrawn _ -> decisionWithdrawn loc
    where
        loc = localeOf lang


reportKindText :: Language -> ReportKind -> Text
reportKindText lang = \case
    TrialBalance -> reportTrial loc
    BalanceSheet -> reportBalanceSheet loc
    IncomeStatement -> reportIncome loc
    where
        loc = localeOf lang


reportBasisText :: Language -> ReportBasis -> Text
reportBasisText lang = \case
    PostedOnly -> basisPosted loc
    IncludingDrafts -> basisDrafts loc
    where
        loc = localeOf lang
