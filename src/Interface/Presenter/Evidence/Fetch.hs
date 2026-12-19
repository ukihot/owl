{- | プレゼンター：原本の明示的な取得（@owl evidence fetch@、設計書 9.11.8）。
取得できなかった理由を、保存していないことと合わせて示す。
-}
module Interface.Presenter.Evidence.Fetch
    ( presentFetchResult
    , presentFetchError
    , presentFetchBadEvidence
    , presentFetchBadPeer
    , presentFetchAmbiguousPeer
    )
where

import Data.Text (Text)
import Data.Word (Word64)

import Data.UUID.Types qualified as UUID

import Domain.Shared.Id (Id (..))
import Infrastructure.OpenBook
    ( Failure (NotSaved)
    , FetchError (..)
    , FetchResult (..)
    , OriginalError (..)
    )
import Interface.Catalog.Cli.Originals
import Interface.Catalog.Language (Language)
import Interface.Catalog.Network.Pulse (StatusText (..), statusText)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentFetchResult :: Language -> Text -> FetchResult -> Outcome
presentFetchResult lang evidence result
    | fetchedAlreadyLocal result =
        succeeded [fetchAlreadyLocalText lang evidence (fetchedBytes result)]
    | otherwise =
        succeeded
            [ fetchDoneText
                lang
                evidence
                (maybe mempty UUID.toText (fetchedFrom result))
                (fetchedBytes result)
            ]


presentFetchBadEvidence :: Language -> Text -> Outcome
presentFetchBadEvidence lang evidence =
    Outcome (Notice Failed [fetchBadEvidenceText lang evidence]) 2


presentFetchBadPeer :: Language -> Text -> Outcome
presentFetchBadPeer lang peer =
    Outcome (Notice Failed [fetchBadPeerText lang peer]) 2


presentFetchAmbiguousPeer :: Language -> Text -> Outcome
presentFetchAmbiguousPeer lang peer =
    Outcome (Notice Failed [fetchAmbiguousPeerText lang peer]) 2


presentFetchError :: Language -> FetchError -> Outcome
presentFetchError lang = \case
    FetchBadAddress address -> failed 2 [fetchBadAddressText lang address]
    FetchNoBook -> failed 4 [fetchNoBookText lang]
    FetchEvidenceNotFound (Id evidence) ->
        failed 1 [fetchNotFoundText lang (UUID.toText evidence)]
    FetchPeerUnavailable (Id peer) ->
        failed 1 [fetchPeerUnavailableText lang (UUID.toText peer)]
    FetchNoCandidate -> failed 4 [fetchNoCandidateText lang]
    FetchNotPermitted -> failed 1 [fetchNotPermittedText lang]
    FetchEngineUnavailable stop ->
        failed 4 [fetchEngineUnavailableText lang (statusText lang False (Stopped stop))]
    FetchTimedOut -> failed 4 [fetchTimedOutText lang]
    FetchRefused peer reason ->
        failed 4 [fetchRefusedText lang (UUID.toText peer) (refusedReason lang reason)]
    FetchInvalidPiece -> failed 4 [fetchInvalidPieceText lang]
    FetchDecryptFailed -> failed 4 [fetchDecryptFailedText lang]
    FetchHashMismatch -> failed 4 [fetchHashMismatchText lang]
    FetchStore err -> Outcome (presentFailure lang plainLabels (NotSaved err)) 4
    FetchOriginal err -> case err of
        CommitFailed failure -> Outcome (presentFailure lang plainLabels failure) 4
        OutputMismatch -> failed 4 [fetchHashMismatchText lang]
        StorageProblem storageErr -> failed 4 [storageErrorText lang storageErr, checkDiskText lang]
        KeyUnavailable -> failed 4 [errKeyUnavailableText lang]
        BadStorageConfig -> failed 4 [errStorageConfigText lang]
        InvalidPeriod -> failed 4 [errInvalidPeriodText lang]
        AlreadyRegistered _ -> failed 4 [alreadyAddedText lang]
        NoLocation -> failed 4 [noLocationText lang]
    where
        failed code lines' = Outcome (Notice Failed lines') code


succeeded :: [Text] -> Outcome
succeeded lines' = Outcome (Notice Succeeded lines') 0


refusedReason :: Language -> Word64 -> Text
refusedReason lang code = case code of
    1 -> fetchRefusedUnreadableText lang
    2 -> fetchRefusedPermissionText lang
    3 -> fetchRefusedMissingText lang
    4 -> fetchRefusedOffsetText lang
    5 -> fetchRefusedCryptoText lang
    other -> fetchRefusedOtherText lang (fromIntegral other)
