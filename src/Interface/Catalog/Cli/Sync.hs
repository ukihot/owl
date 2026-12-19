{-# LANGUAGE TemplateHaskell #-}

{- | 文言：同期のプロセス（@owl serve@・@owl sync@）。
文言の正本は @messages/cli/sync/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Sync
    ( runningText
    , notRunningText
    , endedUnaskedText
    , statusUnreadableText
    , statusNotYetText
    , authenticatedPeerText
    , startedText
    , stoppedText
    , nothingToStopText
    , noBookText
    , alreadyServingText
    , gaveUpText
    , startUnconfirmedText
    , startFailedText
    , stopUnconfirmedText
    , lastActivityText
    , lastActivityUnknownText
    , unsyncedExactText
    , unsyncedUnknownText
    , unsyncedAtLeastText
    , quarantineCountsText
    , conflictYesText
    , conflictNoText
    , conflictUnknownText
    , countsUnknownText
    , noConflictText
    , mergeableDivergenceText
    , conflictHeadingText
    , branchTipText
    , branchTxText
    , conflictSameRecordsText
    , conflictBookWideText
    , conflictInvalidText
    , conflictTrialBalanceDiffText
    , conflictTrialBalanceBalanceText
    , conflictTrialBalanceSeparatorText
    , conflictNoTrialBalanceDiffText
    , conflictGuidanceText
    , resolveDoneText
    , resolveNoConflictText
    , resolveMergeableText
    , resolveBadTipText
    , resolveAmbiguousText
    , resolveEmptyReasonText
    , resolveFailedText
    , quarantineEmptyText
    , quarantineHeadingText
    , quarantineItemText
    , quarantineUnknownText
    , quarantineDiscardedText
    , quarantineNotFoundText
    , quarantineAmbiguousText
    , quarantineProtectedText
    , quarantineDiscardFailedText
    , reasonAwaitingVerificationText
    , reasonMalformedText
    , reasonUnsupportedVersionText
    , reasonForeignRepositoryText
    , reasonUndecryptableText
    , reasonAwaitingKeyText
    , reasonNonCanonicalText
    , reasonInvalidSignatureText
    , reasonRevokedPeerText
    , reasonUnauthorizedText
    , reasonSchemaViolationText
    , reasonDagViolationText
    , reasonEquivocationText
    , reasonDomainViolationText
    , reasonDanglingReferenceText
    , reasonAwaitingParentText
    , reasonAwaitingMembershipText
    , reasonApprovalInvalidText
    , reasonSessionInvalidText
    , reasonCredentialProofInvalidText
    , reasonApprovalRequiredText
    , resolveApprovalRequiredText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/sync"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 開始した時刻、今の状態になった時刻の順に受け取る（生成された関数の引数は、名前の順に並ぶ）。
runningText :: Language -> Text -> Text -> Text
runningText lang startedAt changedAt = running (localeOf lang) changedAt startedAt


notRunningText :: Language -> Text
notRunningText lang = notRunning (localeOf lang)


endedUnaskedText :: Language -> Text -> Text
endedUnaskedText lang = endedUnasked (localeOf lang)


statusUnreadableText :: Language -> Text
statusUnreadableText lang = statusUnreadable (localeOf lang)


statusNotYetText :: Language -> Text
statusNotYetText lang = statusNotYet (localeOf lang)


authenticatedPeerText :: Language -> Text -> Text
authenticatedPeerText lang = authenticatedPeer (localeOf lang)


startedText :: Language -> Text
startedText lang = started (localeOf lang)


stoppedText :: Language -> Text
stoppedText lang = stopped (localeOf lang)


nothingToStopText :: Language -> Text
nothingToStopText lang = nothingToStop (localeOf lang)


noBookText :: Language -> Text -> Text
noBookText lang = noBook (localeOf lang)


alreadyServingText :: Language -> Text
alreadyServingText lang = alreadyServing (localeOf lang)


gaveUpText :: Language -> Text
gaveUpText lang = gaveUp (localeOf lang)


startUnconfirmedText :: Language -> Text
startUnconfirmedText lang = startUnconfirmed (localeOf lang)


startFailedText :: Language -> Text
startFailedText lang = startFailed (localeOf lang)


stopUnconfirmedText :: Language -> Text
stopUnconfirmedText lang = stopUnconfirmed (localeOf lang)


lastActivityText :: Language -> Text -> Text
lastActivityText lang = lastActivity (localeOf lang)


lastActivityUnknownText :: Language -> Text
lastActivityUnknownText lang = lastActivityUnknown (localeOf lang)


unsyncedExactText :: Language -> Int -> Text
unsyncedExactText lang = unsyncedExact (localeOf lang)


unsyncedUnknownText :: Language -> Text
unsyncedUnknownText lang = unsyncedUnknown (localeOf lang)


unsyncedAtLeastText :: Language -> Int -> Text
unsyncedAtLeastText lang = unsyncedAtLeast (localeOf lang)


quarantineCountsText :: Language -> Int -> Int -> Int -> Text
quarantineCountsText = \lang waiting total rejected -> quarantineCounts (localeOf lang) rejected total waiting


conflictYesText :: Language -> Int -> Text
conflictYesText lang = conflictYes (localeOf lang)


conflictNoText :: Language -> Text
conflictNoText lang = conflictNo (localeOf lang)


conflictUnknownText :: Language -> Text
conflictUnknownText lang = conflictUnknown (localeOf lang)


countsUnknownText :: Language -> Text
countsUnknownText lang = countsUnknown (localeOf lang)


noConflictText :: Language -> Text
noConflictText lang = noConflict (localeOf lang)


mergeableDivergenceText :: Language -> Int -> Text
mergeableDivergenceText lang = mergeableDivergence (localeOf lang)


conflictHeadingText :: Language -> Int -> Text
conflictHeadingText lang = conflictHeading (localeOf lang)


branchTipText :: Language -> Text -> Text -> Int -> Text
branchTipText = \lang tip full count -> branchTip (localeOf lang) count full tip


branchTxText :: Language -> Text -> Text -> Text
branchTxText lang tx peer = branchTx (localeOf lang) peer tx


conflictSameRecordsText :: Language -> Text -> Text
conflictSameRecordsText lang = conflictSameRecords (localeOf lang)


conflictBookWideText :: Language -> Text -> Text
conflictBookWideText lang = conflictBookWide (localeOf lang)


conflictInvalidText :: Language -> Text -> Text
conflictInvalidText lang = conflictInvalid (localeOf lang)


conflictTrialBalanceDiffText :: Language -> Text -> Text -> Text
conflictTrialBalanceDiffText lang account balances =
    conflictTrialBalanceDiff (localeOf lang) account balances


conflictTrialBalanceBalanceText :: Language -> Text -> Text -> Text
conflictTrialBalanceBalanceText lang tip balance =
    conflictTrialBalanceBalance (localeOf lang) balance tip


conflictTrialBalanceSeparatorText :: Language -> Text
conflictTrialBalanceSeparatorText lang = conflictTrialBalanceSeparator (localeOf lang)


conflictNoTrialBalanceDiffText :: Language -> Text
conflictNoTrialBalanceDiffText lang = conflictNoTrialBalanceDiff (localeOf lang)


conflictGuidanceText :: Language -> Text
conflictGuidanceText lang = conflictGuidance (localeOf lang)


resolveDoneText :: Language -> Text -> Text
resolveDoneText lang = resolveDone (localeOf lang)


resolveNoConflictText :: Language -> Text
resolveNoConflictText lang = resolveNoConflict (localeOf lang)


resolveMergeableText :: Language -> Text
resolveMergeableText lang = resolveMergeable (localeOf lang)


resolveBadTipText :: Language -> Text -> Text
resolveBadTipText lang = resolveBadTip (localeOf lang)


resolveAmbiguousText :: Language -> Text -> Text
resolveAmbiguousText lang = resolveAmbiguous (localeOf lang)


resolveEmptyReasonText :: Language -> Text
resolveEmptyReasonText lang = resolveEmptyReason (localeOf lang)


resolveFailedText :: Language -> Text -> Text
resolveFailedText lang = resolveFailed (localeOf lang)


quarantineEmptyText :: Language -> Text
quarantineEmptyText lang = quarantineEmpty (localeOf lang)


quarantineHeadingText :: Language -> Int -> Int -> Text
quarantineHeadingText = \lang waiting total -> quarantineHeading (localeOf lang) total waiting


quarantineItemText :: Language -> Text -> Text -> Text -> Text -> Text
quarantineItemText = \lang item reason from at -> quarantineItem (localeOf lang) at from item reason


quarantineUnknownText :: Language -> Text
quarantineUnknownText lang = quarantineUnknown (localeOf lang)


quarantineDiscardedText :: Language -> Text -> Text
quarantineDiscardedText lang = quarantineDiscarded (localeOf lang)


quarantineNotFoundText :: Language -> Text -> Text
quarantineNotFoundText lang = quarantineNotFound (localeOf lang)


quarantineAmbiguousText :: Language -> Text -> Text
quarantineAmbiguousText lang = quarantineAmbiguous (localeOf lang)


quarantineProtectedText :: Language -> Text -> Text
quarantineProtectedText lang = quarantineProtected (localeOf lang)


quarantineDiscardFailedText :: Language -> Text -> Text
quarantineDiscardFailedText lang = quarantineDiscardFailed (localeOf lang)


reasonAwaitingVerificationText :: Language -> Text
reasonAwaitingVerificationText lang = reasonAwaitingVerification (localeOf lang)


reasonMalformedText :: Language -> Text
reasonMalformedText lang = reasonMalformed (localeOf lang)


reasonUnsupportedVersionText :: Language -> Text
reasonUnsupportedVersionText lang = reasonUnsupportedVersion (localeOf lang)


reasonForeignRepositoryText :: Language -> Text
reasonForeignRepositoryText lang = reasonForeignRepository (localeOf lang)


reasonUndecryptableText :: Language -> Text
reasonUndecryptableText lang = reasonUndecryptable (localeOf lang)


reasonAwaitingKeyText :: Language -> Text
reasonAwaitingKeyText lang = reasonAwaitingKey (localeOf lang)


reasonNonCanonicalText :: Language -> Text
reasonNonCanonicalText lang = reasonNonCanonical (localeOf lang)


reasonInvalidSignatureText :: Language -> Text
reasonInvalidSignatureText lang = reasonInvalidSignature (localeOf lang)


reasonRevokedPeerText :: Language -> Text
reasonRevokedPeerText lang = reasonRevokedPeer (localeOf lang)


reasonUnauthorizedText :: Language -> Text
reasonUnauthorizedText lang = reasonUnauthorized (localeOf lang)


reasonSchemaViolationText :: Language -> Text
reasonSchemaViolationText lang = reasonSchemaViolation (localeOf lang)


reasonDagViolationText :: Language -> Text
reasonDagViolationText lang = reasonDagViolation (localeOf lang)


reasonEquivocationText :: Language -> Text
reasonEquivocationText lang = reasonEquivocation (localeOf lang)


reasonDomainViolationText :: Language -> Text
reasonDomainViolationText lang = reasonDomainViolation (localeOf lang)


reasonDanglingReferenceText :: Language -> Text
reasonDanglingReferenceText lang = reasonDanglingReference (localeOf lang)


reasonAwaitingParentText :: Language -> Text
reasonAwaitingParentText lang = reasonAwaitingParent (localeOf lang)


reasonAwaitingMembershipText :: Language -> Text
reasonAwaitingMembershipText lang = reasonAwaitingMembership (localeOf lang)


reasonApprovalInvalidText :: Language -> Text
reasonApprovalInvalidText lang = reasonApprovalInvalid (localeOf lang)


reasonSessionInvalidText :: Language -> Text
reasonSessionInvalidText lang = reasonSessionInvalid (localeOf lang)


reasonCredentialProofInvalidText :: Language -> Text
reasonCredentialProofInvalidText lang = reasonCredentialProofInvalid (localeOf lang)


reasonApprovalRequiredText :: Language -> Text
reasonApprovalRequiredText lang = reasonApprovalRequired (localeOf lang)


resolveApprovalRequiredText :: Language -> Text
resolveApprovalRequiredText lang = resolveApprovalRequired (localeOf lang)
