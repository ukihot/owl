{- | プレゼンター：同期のプロセスの状態と、起動・停止の結果（FR-SYN-009、設計書 9.9.1）。

終わったプロセスの最後の状態（待受・認証済みの端末）は、今のことのように見せない。
まだ分からないこと（未同期の確定値・最後の活動・競合の有無）は零や「問題なし」とせず、
分からないと示す。競合・Quarantine の表示に、復号した中身は含めない。
-}
module Interface.Presenter.Sync.Service
    ( presentSyncView
    , presentSyncReport
    , presentSyncCounts
    , presentSyncStart
    , presentSyncStop
    , presentServeEnd
    , presentSyncFailure
    , presentConflicts
    , presentResolved
    , presentResolveNoConflict
    , presentResolveMergeable
    , presentResolveBadTip
    , presentResolveAmbiguous
    , presentMergeError
    , presentQuarantine
    , presentQuarantineDiscarded
    , presentQuarantineNotFound
    , presentQuarantineAmbiguous
    , presentQuarantineProtected
    , presentQuarantineDiscardFailed
    )
where

import Data.List (nub)
import Data.List.NonEmpty (toList)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.UUID.Types (UUID)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Shared.Check (Finding (..), checkFindings, checkId)
import Domain.Shared.Id (Id (..), Kind (KPeer, KTx))
import Domain.Shared.IdResolution (displayIdAmong)
import Domain.Shared.Ref (displayRef)
import Infrastructure.OpenBook
    ( ConflictKind (..)
    , ConflictReport (..)
    , Failure (NotSaved)
    , MergeError (..)
    , QuarantineReason (..)
    , Quarantined (..)
    , SyncFailure (..)
    , TrialBalanceDifference (..)
    )
import Interface.Catalog.Cli.Sync
import Interface.Catalog.Language (Language)
import Interface.Catalog.Network.Pulse (StatusText (..), statusText)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Query.NetworkPulse (LinkStatus (..))
import Query.SyncView (SavedStatus (..), SyncCounts (..), SyncReport (..), SyncView (..))


-- | 動いているプロセスの今の状態（hushway の様子と、認証済みの端末）。
presentSyncView :: Language -> SyncView -> [Text]
presentSyncView lang v = linkText : map (authenticatedPeerText lang . UUID.toText) (syncPeers v)
    where
        linkText = statusText lang False case syncLink v of
            Online -> ListeningWith (syncAddress v) (length (syncPeers v))
            Unreachable failure -> UnreachableWith failure
            EngineAbsent -> NotRunning
            EngineLost stop -> Stopped stop


presentSyncReport :: Language -> SyncReport -> Maybe SyncCounts -> Outcome
presentSyncReport lang report counts =
    downgrade (base <> presentSyncCounts lang counts)
    where
        (base, clean) = case (reportServing report, reportStatus report) of
            (True, SavedStatus v) ->
                ( [runningText lang (instant (syncStartedAt v)) (instant (syncChangedAt v))]
                    <> presentSyncView lang v
                , syncLink v == Online
                )
            (True, UnreadableStatus) -> ([statusUnreadableText lang], False)
            (True, NoStatus) -> ([statusNotYetText lang], False)
            (False, NoStatus) -> ([notRunningText lang], True)
            (False, UnreadableStatus) ->
                ([notRunningText lang, statusUnreadableText lang], False)
            (False, SavedStatus v) ->
                ( [endedUnaskedText lang (instant (syncChangedAt v))]
                    <> [statusText lang False (Stopped stop) | EngineLost stop <- [syncLink v]]
                    <> [notRunningText lang]
                , False
                )
        downgrade lines'
            | clean && countsClean counts = succeeded lines'
            | otherwise = warned lines'


-- | 件数がすべて確かめられ、問題がないか。分からないものがあれば成功にしない。
countsClean :: Maybe SyncCounts -> Bool
countsClean = \case
    Nothing -> False
    Just counts ->
        countsConflict counts == Just False
            && countsConflictTips counts <= 1
            && countsQuarantineTotal counts == 0
            && countsUnsynced counts == Just 0


presentSyncCounts :: Language -> Maybe SyncCounts -> [Text]
presentSyncCounts lang = \case
    Nothing -> [countsUnknownText lang]
    Just counts ->
        [ maybe (lastActivityUnknownText lang) (lastActivityText lang . instant) (countsLastActivityAt counts)
        , unsyncedLine
        , quarantineCountsText
            lang
            (countsQuarantineWaiting counts)
            (countsQuarantineTotal counts)
            (countsQuarantineTotal counts - countsQuarantineWaiting counts)
        , conflictLine
        ]
        where
            unsyncedLine = case countsUnsynced counts of
                Just count -> unsyncedExactText lang count
                Nothing
                    | countsUnsyncedAtLeast counts > 0 ->
                        unsyncedAtLeastText lang (countsUnsyncedAtLeast counts)
                    | otherwise -> unsyncedUnknownText lang
            conflictLine = case countsConflict counts of
                Just True -> conflictYesText lang (countsConflictTips counts)
                Just False
                    | countsConflictTips counts > 1 ->
                        mergeableDivergenceText lang (countsConflictTips counts)
                    | otherwise -> conflictNoText lang
                Nothing -> conflictUnknownText lang


presentSyncStart :: Language -> Either SyncFailure SyncView -> Outcome
presentSyncStart lang = \case
    Left e -> failed lang e
    Right v -> succeeded ([startedText lang] <> presentSyncView lang v)


presentSyncStop :: Language -> Either SyncFailure Bool -> Outcome
presentSyncStop lang = \case
    Left e -> failed lang e
    Right True -> succeeded [stoppedText lang]
    Right False -> succeeded [nothingToStopText lang]


-- | @owl serve@ が終わったとき。
presentServeEnd :: Language -> Either SyncFailure () -> Outcome
presentServeEnd lang = either (failed lang) (const (succeeded [stoppedText lang]))


-- | 競合の確認（FR-DST-008）。系列ごとの Tx と記録した端末、競合の種類を示す。
presentConflicts
    :: Language -> Maybe (ConflictReport, [(Id 'KTx, UUID)]) -> Outcome
presentConflicts lang = \case
    Nothing -> succeeded [noConflictText lang]
    Just (report, txPeers)
        | null (conflictKinds report) ->
            succeeded [mergeableDivergenceText lang (length tips)]
        | otherwise ->
            warned
                ( [conflictHeadingText lang (length tips)]
                    <> concatMap branchLines (conflictBranches report)
                    <> map kindLine (conflictKinds report)
                    <> trialBalanceLines
                    <> [conflictGuidanceText lang]
                )
        where
            tips = toList (conflictTips report)
            allTxs = nub (tips <> concatMap snd (conflictBranches report))
            displayTx = displayIdAmong allTxs
            knownPeers = nub (map (Id :: UUID -> Id 'KPeer) (map snd txPeers))
            peerOf tx = case lookup tx txPeers of
                Just peer ->
                    T.unwords
                        [displayIdAmong knownPeers (Id peer), UUID.toText peer]
                Nothing -> quarantineUnknownText lang
            branchLines (tip, txs) =
                branchTipText
                    lang
                    (displayTx tip)
                    (UUID.toText (unId tip))
                    (length txs)
                    : [branchTxText lang (displayTx tx) (peerOf tx) | tx <- txs]
            trialBalanceLines = case conflictTrialBalance report of
                [] -> [conflictNoTrialBalanceDiffText lang]
                diffs -> map diffLine diffs
            diffLine d =
                conflictTrialBalanceDiffText
                    lang
                    (T.unwords (filter (not . T.null) [diffAccountCode d, diffAccountName d]))
                    ( T.intercalate
                        (conflictTrialBalanceSeparatorText lang)
                        [ conflictTrialBalanceBalanceText lang (displayTx tip) (T.show balance)
                        | (tip, balance) <- diffBalances d
                        ]
                    )
            kindLine = \case
                ConflictSameRecords records ->
                    conflictSameRecordsText
                        lang
                        (T.unwords (map UUID.toText (toList records)))
                ConflictBookWide txs ->
                    conflictBookWideText lang (T.unwords (map displayTx (toList txs)))
                ConflictInvalid checks ->
                    conflictInvalidText
                        lang
                        ( T.unwords
                            [ T.unwords
                                ( checkId check
                                    : [displayRef ref | Finding refs <- checkFindings check, ref <- refs]
                                )
                            | check <- checks
                            ]
                        )
            unId (Id u) = u


presentResolved :: Language -> Text -> Outcome
presentResolved lang tip = succeeded [resolveDoneText lang tip]


presentResolveNoConflict :: Language -> Outcome
presentResolveNoConflict lang = Outcome (Notice Failed [resolveNoConflictText lang]) 1


presentResolveMergeable :: Language -> Outcome
presentResolveMergeable lang = Outcome (Notice Failed [resolveMergeableText lang]) 1


presentResolveBadTip :: Language -> Text -> Outcome
presentResolveBadTip lang tip = Outcome (Notice Failed [resolveBadTipText lang tip]) 2


presentResolveAmbiguous :: Language -> Text -> Outcome
presentResolveAmbiguous lang tip =
    Outcome (Notice Failed [resolveAmbiguousText lang tip]) 2


presentMergeError :: Language -> MergeError -> Outcome
presentMergeError lang = \case
    EmptyResolveReason -> Outcome (Notice Failed [resolveEmptyReasonText lang]) 2
    ResolveApprovalRequired -> Outcome (Notice Failed [resolveApprovalRequiredText lang]) 1
    NothingToMerge -> presentResolveNoConflict lang
    UnknownLocalTip tip -> presentResolveBadTip lang (displayIdAmong [tip] tip)
    err -> Outcome (Notice Failed [resolveFailedText lang (T.show err)]) 1


-- | Quarantine の一覧（9.11.6）。中身の平文は示さない。
presentQuarantine :: Language -> [Quarantined] -> Outcome
presentQuarantine lang items
    | null items = succeeded [quarantineEmptyText lang]
    | otherwise =
        warned
            ( quarantineHeadingText lang waiting (length items)
                : map itemLine items
            )
    where
        waiting = length (filter (waitingReason . quarantinedReason) items)
        waitingReason = \case
            Nothing -> True
            Just AwaitingKey -> True
            Just AwaitingParent -> True
            Just AwaitingMembership -> True
            Just _ -> False
        itemLine item =
            quarantineItemText
                lang
                (UUID.toText (quarantinedObject item))
                (reasonText lang (quarantinedReason item))
                (maybe (quarantineUnknownText lang) UUID.toText (quarantinedFrom item))
                (maybe (quarantineUnknownText lang) instant (quarantinedAt item))


reasonText :: Language -> Maybe QuarantineReason -> Text
reasonText lang = \case
    Nothing -> reasonAwaitingVerificationText lang
    Just Malformed -> reasonMalformedText lang
    Just UnsupportedVersion -> reasonUnsupportedVersionText lang
    Just ForeignRepository -> reasonForeignRepositoryText lang
    Just Undecryptable -> reasonUndecryptableText lang
    Just AwaitingKey -> reasonAwaitingKeyText lang
    Just NonCanonical -> reasonNonCanonicalText lang
    Just InvalidSignature -> reasonInvalidSignatureText lang
    Just RevokedPeer -> reasonRevokedPeerText lang
    Just Unauthorized -> reasonUnauthorizedText lang
    Just SchemaViolation -> reasonSchemaViolationText lang
    Just DagViolation -> reasonDagViolationText lang
    Just EquivocationReason -> reasonEquivocationText lang
    Just DomainViolation -> reasonDomainViolationText lang
    Just DanglingReference -> reasonDanglingReferenceText lang
    Just AwaitingParent -> reasonAwaitingParentText lang
    Just AwaitingMembership -> reasonAwaitingMembershipText lang
    Just ApprovalInvalid -> reasonApprovalInvalidText lang
    Just SessionInvalid -> reasonSessionInvalidText lang
    Just CredentialProofInvalid -> reasonCredentialProofInvalidText lang
    Just ApprovalRequired -> reasonApprovalRequiredText lang


presentQuarantineDiscarded :: Language -> UUID -> Outcome
presentQuarantineDiscarded lang objectId =
    succeeded [quarantineDiscardedText lang (UUID.toText objectId)]


presentQuarantineNotFound :: Language -> Text -> Outcome
presentQuarantineNotFound lang wanted =
    Outcome (Notice Failed [quarantineNotFoundText lang wanted]) 1


presentQuarantineAmbiguous :: Language -> Text -> Outcome
presentQuarantineAmbiguous lang wanted =
    Outcome (Notice Failed [quarantineAmbiguousText lang wanted]) 2


presentQuarantineProtected :: Language -> UUID -> Outcome
presentQuarantineProtected lang objectId =
    Outcome (Notice Failed [quarantineProtectedText lang (UUID.toText objectId)]) 1


presentQuarantineDiscardFailed :: Language -> UUID -> Outcome
presentQuarantineDiscardFailed lang objectId =
    Outcome (Notice Failed [quarantineDiscardFailedText lang (UUID.toText objectId)]) 4


presentSyncFailure :: Language -> SyncFailure -> Outcome
presentSyncFailure = failed


-- * 内部


succeeded, warned :: [Text] -> Outcome
succeeded ls = Outcome (Notice Succeeded ls) 0
warned ls = Outcome (Notice Failed ls) 3


failed :: Language -> SyncFailure -> Outcome
failed lang e = Outcome notice 4
    where
        notice = case e of
            SyncNoBook path -> Notice Failed [noBookText lang (T.pack path)]
            SyncStore reason -> presentFailure lang plainLabels (NotSaved reason)
            AlreadyServing -> Notice Failed [alreadyServingText lang]
            EngineGaveUp stop -> Notice Failed [gaveUpText lang, statusText lang False (Stopped stop)]
            StartUnconfirmed -> Notice Failed [startUnconfirmedText lang]
            StartFailed -> Notice Failed [startFailedText lang]
            StopUnconfirmed -> Notice Failed [stopUnconfirmedText lang]


instant :: UTCTime -> Text
instant = T.pack . iso8601Show
