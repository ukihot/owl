{- | プレゼンター：帳簿の検査・ロックの解除・バックアップ・復元の結果を、示す行と終了コード（11.6）にする。

検査は Error（終了コード 1）・Warning（3）・Info を分け、署名検証の範囲と限界を必ず示す（9.4.3、NFR-SEC-009）。
環境の失敗は 4。
-}
module Interface.Presenter.Book.Maintenance
    ( Outcome (..)
    , presentCheck
    , presentUnlock
    , presentBackup
    , presentVerify
    , presentRestore
    )
where

import Data.Time.Format.ISO8601 (iso8601Show)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Infrastructure.OpenBook
import Interface.Catalog.Book.Maintenance
import Interface.Catalog.Failure (listSeparator)
import Interface.Catalog.Failure.Reason (storeReasonText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Failure (errorName, plainLabels, presentFailure)
import Interface.Presenter.Notice (Notice (..), Tone (..))


-- | 示す知らせと、終了コード。
data Outcome = Outcome {
    outcomeNotice :: Notice
    , outcomeExit :: Int
    }
    deriving stock (Eq, Show)


presentCheck :: Language -> Either StoreError BookCheck -> Outcome
presentCheck lang = \case
    Left e -> storeFailure lang e
    Right c ->
        let
            report = checkedReport c
            errors =
                [ line
                | problems@(_ : _) <- [reportProblems report]
                , line <- [IntegrityErrors (T.intercalate listSeparator (map errorName problems)), ViewOnly]
                ]
            warnings =
                [UnreachableTxs (length (reportUnreachable report)) | not (null (reportUnreachable report))]
                    <> concat
                        [ [RolledBack (fromIntegral now) (fromIntegral before), SyncToCheck]
                        | Just (now, before) <- [reportRollback report]
                        ]
                    <> concat [[SeenUnreadable, SyncToCheck] | reportSeenLost report]
                    <> concat [[Leftover (T.pack path), RemoveLeftovers] | path <- reportLeftovers report]
            info = [PendingTxs (length (reportPending report)) | not (null (reportPending report))]
            summary = if checkedTxs c == 0 then NoBookYet else BookChecked (checkedTxs c) (checkedTips c)
            exit
                | not (null errors) = 1
                | not (null warnings) = 3
                | otherwise = 0
        in
            Outcome
                ( Notice
                    (if null errors then Succeeded else Failed)
                    (map say (summary : errors <> warnings <> info <> [CheckLimits]))
                )
                exit
    where
        say = maintenanceText lang


presentUnlock :: Language -> Either StoreError (Maybe LockOwner) -> Outcome
presentUnlock lang = \case
    Left e -> storeFailure lang e
    Right Nothing -> done lang [NoLock]
    Right (Just o) ->
        done
            lang
            [ LockReleased
                (T.show (ownerProcess o))
                (UUID.toText (ownerPeer o))
                (T.pack (iso8601Show (ownerSince o)))
            ]


presentBackup :: Language -> Either BackupError BackupReport -> Outcome
presentBackup lang = \case
    Left e -> backupFailure lang e
    Right r ->
        done
            lang
            [ BackupWritten (T.pack (backupPath r)) (backupObjects r) (backupTxCount r)
            , OriginalsLeft (backupOriginalsLeft r)
            , BackupHandling
            ]


presentVerify :: Language -> Either BackupError Int -> Outcome
presentVerify lang = \case
    Left e -> backupFailure lang e
    Right n -> done lang [BackupIntact n]


presentRestore :: Language -> Either BackupError RestoreReport -> Outcome
presentRestore lang = \case
    Left e -> backupFailure lang e
    Right r
        | restoredMatches r ->
            done
                lang
                [Restored (T.pack (restoredPath r)) (restoredTxCount r), RestoredMatches, RegisterBeforeSync]
        | otherwise ->
            Outcome
                ( Notice
                    Failed
                    (map (maintenanceText lang) [Restored (T.pack (restoredPath r)) (restoredTxCount r), RestoredDiffers])
                )
                1


-- * 内部


done :: Language -> [MaintenanceMessage] -> Outcome
done lang messages = Outcome (Notice Succeeded (map (maintenanceText lang) messages)) 0


storeFailure :: Language -> StoreError -> Outcome
storeFailure lang e = Outcome (presentFailure lang plainLabels (NotSaved e)) 4


backupFailure :: Language -> BackupError -> Outcome
backupFailure lang e = Outcome (Notice Failed (lines' e)) 4
    where
        say = maintenanceText lang
        lines' = \case
            BackupStore s -> say BookUnreadable : noticeLines (presentFailure lang plainLabels (NotSaved s))
            NotABook path -> [say (NotABookFolder (T.pack path))]
            OriginalsUnsupported -> [say OriginalsNotSupported]
            TargetExists path -> [say (AlreadyThere (T.pack path))]
            NotABackup path reason -> [say (NotABackupFolder (T.pack path) (storeReasonText lang reason))]
            BackupDamaged damage -> say BackupMismatch : map (say . damaged) damage
            RestoredUnreadable s -> say RestoredBookUnreadable : noticeLines (presentFailure lang plainLabels (NotSaved s))
            BackupFailed reason -> [say (MaintenanceFailed (storeReasonText lang reason))]
        damaged = \case
            MissingFile path -> MissingItem (T.pack path)
            AlteredFile path -> AlteredItem (T.pack path)
            UnlistedFile path -> UnlistedItem (T.pack path)
            LinkedFile path -> LinkedItem (T.pack path)
            ForeignIdentity -> ForeignBookIdentity
