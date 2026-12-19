{- | 同期の件数の組み立て（@owl sync status@、FR-SYN-009、設計書 9.11）。

Quarantine・競合・他の端末の Manifest から 'SyncCounts' を作る。帳簿を読めなくても
Quarantine の件数だけは示せるよう、部分的に分かったものはそのまま返し、
分からないものは 'Nothing' にする（零や「問題なし」にしない）。
-}
module Infrastructure.Sync.Overview
    ( syncCounts
    , quarantineWaiting
    , isWaitingReason
    )
where

import Control.Exception (IOException, try)
import Data.List.NonEmpty (toList)
import Data.Maybe (catMaybes, isJust, isNothing, mapMaybe)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import System.Directory (getModificationTime)

import Data.Map.Strict qualified as Map

import Application.Command.Merge (ConflictReport (..))
import Domain.Book (bookMembership)
import Domain.Membership (findAllMembers, memberPeer, memberRevokedAt, membershipOrganization)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.OpenBook.Session (OpenBook (..), openBook)
import Infrastructure.Store.Manifest (Manifest (..), loadManifest, manifestPath)
import Infrastructure.Sync.Store
    ( QuarantineReason (..)
    , Quarantined (..)
    , listQuarantine
    , syncConflicts
    )
import Query.SyncView (ManifestSummary (..), SyncCounts (..), estimateUnsynced)


-- | 親・Membership・鍵の到着を待っている（再検証で進む見込みのある）理由。
isWaitingReason :: Maybe QuarantineReason -> Bool
isWaitingReason = \case
    -- 理由がまだ付いていないものは、検証が終わっていないものとして待機に数える
    Nothing -> True
    Just AwaitingKey -> True
    Just AwaitingParent -> True
    Just AwaitingMembership -> True
    Just _ -> False


quarantineWaiting :: [Quarantined] -> Int
quarantineWaiting = length . filter (isWaitingReason . quarantinedReason)


{- | この端末（@peer@）から見た帳簿（@root@）の同期の件数。

最後の活動は、Quarantine に入った時刻と、他の現役端末の Manifest をこの端末に
書いた時刻のうち最も新しいもの。どちらも「受け取ってここに残っている」記録で、
同期が完了したことや、相手が今もその状態であることの証明ではない。
-}
syncCounts :: KeyStore -> FilePath -> UUID -> IO SyncCounts
syncCounts keys root peer = do
    quarantined <- listQuarantine root
    conflicts <- syncConflicts keys root peer
    opened <- openBook keys peer (declaredUser "owner") root
    (unsynced, atLeast, manifestTimes) <- case opened of
        Left _ -> pure (Nothing, 0, [])
        Right session -> case openedRepository session of
            Nothing -> pure (Nothing, 0, [])
            Just book -> do
                let
                    membership = bookMembership (openedState session)
                    others =
                        [ memberPeer member
                        | member <- findAllMembers membership
                        , isNothing (memberRevokedAt member)
                        , memberPeer member /= Id peer
                        ]
                summaries <- traverse (summaryOf book) others
                times <- traverse (manifestTime . unId) others
                let
                    (exact, lower) =
                        estimateUnsynced
                            (Map.size (openedHistory session))
                            (Map.keys (openedHistory session))
                            (isJust (membershipOrganization membership))
                            summaries
                pure (exact, lower, catMaybes times)
    let
        (conflict, tips) = case conflicts of
            Left _ -> (Nothing, 0)
            Right Nothing -> (Just False, 0)
            Right (Just (report, _)) ->
                (Just (not (null (conflictKinds report))), length (toList (conflictTips report)))
        activity =
            maximumMaybe
                (mapMaybe quarantinedAt quarantined <> manifestTimes)
    pure
        SyncCounts {
            countsLastActivityAt = activity
            , countsUnsynced = unsynced
            , countsUnsyncedAtLeast = atLeast
            , countsQuarantineWaiting = quarantineWaiting quarantined
            , countsQuarantineTotal = length quarantined
            , countsConflict = conflict
            , countsConflictTips = tips
            }
    where
        unId (Id u) = u
        summaryOf book (Id other) =
            loadManifest keys root book other >>= \case
                Right (Just (manifest, _)) ->
                    pure
                        ( Just
                            ( ManifestSummary
                                (Map.keys (manifestTips manifest))
                                (manifestTxCount manifest)
                            )
                        )
                _ -> pure Nothing
        manifestTime :: UUID -> IO (Maybe UTCTime)
        manifestTime other =
            either (const Nothing) Just
                <$> try @IOException (getModificationTime (manifestPath root other))
        maximumMaybe :: [UTCTime] -> Maybe UTCTime
        maximumMaybe = \case
            [] -> Nothing
            times -> Just (maximum times)
