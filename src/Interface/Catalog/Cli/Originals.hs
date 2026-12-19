{-# LANGUAGE TemplateHaskell #-}

module Interface.Catalog.Cli.Originals
    ( confirmOriginalsText
    , cancelledExportText
    , checkDiskText
    , badReferenceText
    , noDecisionText
    , practiceLabelText
    , priorDecisionText
    , pastObservationText
    , staleIndexText
    , noIndexText
    , orphanLabelText
    , rowsLabelText
    , noBookText
    , unknownFieldText
    , checkResultText
    , missingSourceText
    , indexCreatedText
    , currentIndexText
    , alreadyAddedText
    , verifiedRowsText
    , noLocationText
    , fetchDoneText
    , fetchAlreadyLocalText
    , fetchBadEvidenceText
    , fetchBadPeerText
    , fetchAmbiguousPeerText
    , fetchBadAddressText
    , fetchNoBookText
    , fetchNotFoundText
    , fetchPeerUnavailableText
    , fetchNoCandidateText
    , fetchNotPermittedText
    , fetchEngineUnavailableText
    , fetchTimedOutText
    , fetchRefusedText
    , fetchRefusedUnreadableText
    , fetchRefusedPermissionText
    , fetchRefusedMissingText
    , fetchRefusedOffsetText
    , fetchRefusedCryptoText
    , fetchRefusedOtherText
    , fetchInvalidPieceText
    , fetchDecryptFailedText
    , fetchHashMismatchText
    , fetchFailedText
    , providerText
    , operationText
    , availabilityText
    , arrangementText
    , complianceText
    , elapsedText
    , verifyResultText
    , storageErrorText
    , errKeyUnavailableText
    , errStorageConfigText
    , errInvalidPeriodText
    , errOutputMismatchText
    , scanWaitingText
    , scanDoneText
    , scanTruncatedText
    , scanDespiteText
    , putDoneText
    , s3CredentialsMissingText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Domain.Preservation.Compliance (ComplianceResult (..))
import Domain.Preservation.Practice (SearchArrangement (..))
import Domain.Storage.Location (Availability (..), VerificationResult (..))
import Domain.Storage.Provider (ProviderType (..), StorageOperation (..))
import Infrastructure.Storage.Local (StorageError (..))
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {settingsDirectory = "messages/cli/originals", settingsBaseLocale = "en"}
    ["en", "ja"]
 )


confirmOriginalsText :: Language -> Text
confirmOriginalsText lang = confirmOriginals (localeOf lang)


cancelledExportText :: Language -> Text
cancelledExportText lang = cancelledExport (localeOf lang)


checkDiskText :: Language -> Text
checkDiskText lang = checkDisk (localeOf lang)


badReferenceText :: Language -> Text
badReferenceText lang = badReference (localeOf lang)


noDecisionText :: Language -> Text
noDecisionText lang = noDecision (localeOf lang)


practiceLabelText :: Language -> Text
practiceLabelText lang = practiceLabel (localeOf lang)


priorDecisionText :: Language -> Text
priorDecisionText lang = priorDecision (localeOf lang)


pastObservationText :: Language -> Text
pastObservationText lang = pastObservation (localeOf lang)


staleIndexText :: Language -> Text
staleIndexText lang = staleIndex (localeOf lang)


noIndexText :: Language -> Text
noIndexText lang = noIndex (localeOf lang)


orphanLabelText :: Language -> Text
orphanLabelText lang = orphanLabel (localeOf lang)


rowsLabelText :: Language -> Text
rowsLabelText lang = rowsLabel (localeOf lang)


noBookText :: Language -> Text
noBookText lang = noBook (localeOf lang)


unknownFieldText :: Language -> Text
unknownFieldText lang = unknownField (localeOf lang)


checkResultText :: Language -> Text
checkResultText lang = checkResult (localeOf lang)


missingSourceText :: Language -> Text
missingSourceText lang = missingSource (localeOf lang)


indexCreatedText :: Language -> Text
indexCreatedText lang = indexCreated (localeOf lang)


currentIndexText :: Language -> Text
currentIndexText lang = currentIndex (localeOf lang)


alreadyAddedText :: Language -> Text
alreadyAddedText lang = alreadyAdded (localeOf lang)


verifiedRowsText :: Language -> Text
verifiedRowsText lang = verifiedRows (localeOf lang)


noLocationText :: Language -> Text
noLocationText lang = noLocation (localeOf lang)


fetchDoneText :: Language -> Text -> Text -> Int -> Text
fetchDoneText = \lang evidence peer bytes -> fetchDone (localeOf lang) bytes evidence peer


fetchAlreadyLocalText :: Language -> Text -> Int -> Text
fetchAlreadyLocalText = \lang evidence bytes -> fetchAlreadyLocal (localeOf lang) bytes evidence


fetchBadEvidenceText :: Language -> Text -> Text
fetchBadEvidenceText lang = fetchBadEvidence (localeOf lang)


fetchBadPeerText :: Language -> Text -> Text
fetchBadPeerText lang = fetchBadPeer (localeOf lang)


fetchAmbiguousPeerText :: Language -> Text -> Text
fetchAmbiguousPeerText lang = fetchAmbiguousPeer (localeOf lang)


fetchBadAddressText :: Language -> Text -> Text
fetchBadAddressText lang = fetchBadAddress (localeOf lang)


fetchNoBookText :: Language -> Text
fetchNoBookText lang = fetchNoBook (localeOf lang)


fetchNotFoundText :: Language -> Text -> Text
fetchNotFoundText lang = fetchNotFound (localeOf lang)


fetchPeerUnavailableText :: Language -> Text -> Text
fetchPeerUnavailableText lang = fetchPeerUnavailable (localeOf lang)


fetchNoCandidateText :: Language -> Text
fetchNoCandidateText lang = fetchNoCandidate (localeOf lang)


fetchNotPermittedText :: Language -> Text
fetchNotPermittedText lang = fetchNotPermitted (localeOf lang)


fetchEngineUnavailableText :: Language -> Text -> Text
fetchEngineUnavailableText lang = fetchEngineUnavailable (localeOf lang)


fetchTimedOutText :: Language -> Text
fetchTimedOutText lang = fetchTimedOut (localeOf lang)


fetchRefusedText :: Language -> Text -> Text -> Text
fetchRefusedText lang = fetchRefused (localeOf lang)


fetchRefusedUnreadableText :: Language -> Text
fetchRefusedUnreadableText lang = fetchRefusedUnreadable (localeOf lang)


fetchRefusedPermissionText :: Language -> Text
fetchRefusedPermissionText lang = fetchRefusedPermission (localeOf lang)


fetchRefusedMissingText :: Language -> Text
fetchRefusedMissingText lang = fetchRefusedMissing (localeOf lang)


fetchRefusedOffsetText :: Language -> Text
fetchRefusedOffsetText lang = fetchRefusedOffset (localeOf lang)


fetchRefusedCryptoText :: Language -> Text
fetchRefusedCryptoText lang = fetchRefusedCrypto (localeOf lang)


fetchRefusedOtherText :: Language -> Int -> Text
fetchRefusedOtherText lang = fetchRefusedOther (localeOf lang)


fetchInvalidPieceText :: Language -> Text
fetchInvalidPieceText lang = fetchInvalidPiece (localeOf lang)


fetchDecryptFailedText :: Language -> Text
fetchDecryptFailedText lang = fetchDecryptFailed (localeOf lang)


fetchHashMismatchText :: Language -> Text
fetchHashMismatchText lang = fetchHashMismatch (localeOf lang)


fetchFailedText :: Language -> Text -> Text
fetchFailedText lang = fetchFailed (localeOf lang)


providerText :: Language -> ProviderType -> Text
providerText lang = \case
    LocalFilesystem -> providerLocal loc
    ExternalDisk -> providerExternal loc
    NetworkFilesystem -> providerNetwork loc
    ObjectStorage -> providerObject loc
    PeerHosted -> providerPeer loc
    where
        loc = localeOf lang


operationText :: Language -> StorageOperation -> Text
operationText lang = \case
    ListObjects -> opList loc
    ReadObject -> opRead loc
    WriteObject -> opWrite loc
    VerifyObject -> opVerify loc
    DeleteObject -> opDelete loc
    MoveObject -> opMove loc
    GetMetadata -> opMetadata loc
    CheckAvailability -> opAvailability loc
    CheckRetention -> opRetention loc
    EnumerateCandidates -> opEnumerate loc
    where
        loc = localeOf lang


availabilityText :: Language -> Availability -> Text
availabilityText lang = \case
    Claimed -> availClaimed loc
    Verified -> availVerified loc
    Online -> availOnline loc
    Offline -> availOffline loc
    Unreachable -> availUnreachable loc
    Missing -> availMissing loc
    Corrupted -> availCorrupted loc
    Unknown -> availUnknown loc
    where
        loc = localeOf lang


arrangementText :: Language -> SearchArrangement -> Text
arrangementText lang = \case
    SearchFunction -> arrangementSearch loc
    SalesThresholdExemption -> arrangementSales loc
    OrganizedPaperOutput -> arrangementPaper loc
    GraceMeasure -> arrangementGrace loc
    OtherException detail -> arrangementOther loc detail
    where
        loc = localeOf lang


complianceText :: Language -> ComplianceResult -> Text
complianceText lang = \case
    Compliant -> complianceCompliant loc
    PartiallyCompliant -> compliancePartial loc
    NonCompliant -> complianceNon loc
    NotApplicable -> complianceNA loc
    NeedsReview -> complianceReview loc
    NotEvaluated -> complianceNotEvaluated loc
    where
        loc = localeOf lang


elapsedText :: Language -> Int -> Text
elapsedText lang seconds
    | seconds >= 86400 = elapsedDays loc (seconds `div` 86400)
    | seconds >= 3600 = elapsedHours loc (seconds `div` 3600)
    | seconds >= 60 = elapsedMinutes loc (seconds `div` 60)
    | otherwise = elapsedNow loc
    where
        loc = localeOf lang


verifyResultText :: Language -> VerificationResult -> Text
verifyResultText lang = \case
    Passed -> verifyPassed loc
    _ -> verifyFailed loc
    where
        loc = localeOf lang


errKeyUnavailableText :: Language -> Text
errKeyUnavailableText lang = errKeyUnavailable (localeOf lang)


errStorageConfigText :: Language -> Text
errStorageConfigText lang = errStorageConfig (localeOf lang)


scanWaitingText :: Language -> Text
scanWaitingText lang = scanWaiting (localeOf lang)


scanDoneText :: Language -> Int -> Int -> Int -> Int -> Text
scanDoneText lang candidates identified recorded skipped =
    scanDone (localeOf lang) candidates identified recorded skipped


scanTruncatedText :: Language -> Text
scanTruncatedText lang = scanTruncated (localeOf lang)


scanDespiteText :: Language -> Text
scanDespiteText lang = scanDespite (localeOf lang)


putDoneText :: Language -> Text
putDoneText lang = putDone (localeOf lang)


s3CredentialsMissingText :: Language -> Text
s3CredentialsMissingText lang = s3CredentialsMissing (localeOf lang)


errInvalidPeriodText :: Language -> Text
errInvalidPeriodText lang = errInvalidPeriod (localeOf lang)


errOutputMismatchText :: Language -> Text
errOutputMismatchText lang = errOutputMismatch (localeOf lang)


storageErrorText :: Language -> StorageError -> Text
storageErrorText lang = \case
    ProviderUnreachable -> errStorageUnreachable loc
    PermissionDenied -> errStoragePermission loc
    ObjectMissing -> errStorageMissing loc
    StorageFull -> errStorageFull loc
    UnsupportedOperation op -> errStorageUnsupported loc (operationText lang op)
    ProviderFailure -> errStorageFailure loc
    BadHash -> errStorageBadHash loc
    EndpointUnsupported -> errStorageEndpoint loc
    where
        loc = localeOf lang
