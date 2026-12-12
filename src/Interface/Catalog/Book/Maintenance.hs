{-# LANGUAGE TemplateHaskell #-}

{- | 文言：帳簿の検査・ロックの解除・バックアップ・復元（設計書 9.4・9.5.3・9.14、UX-019）。
文言の正本は @messages/book/maintenance/@ の JSON 定義（キーは構成子名）。
-}
module Interface.Catalog.Book.Maintenance
    ( MaintenanceMessage (..)
    , maintenanceText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/book/maintenance"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data MaintenanceMessage
    = -- | 正本の Tx の数・末端の数
      BookChecked Int Int
    | NoBookYet
    | -- | 完全性の問題（規則の名前）
      IntegrityErrors Text
    | ViewOnly
    | -- | Manifest の更新の前に中断した Tx の数
      PendingTxs Int
    | -- | 正本に含めない Tx の数
      UnreachableTxs Int
    | -- | 自端末の Manifest の番号・以前に受け入れた番号
      RolledBack Int Int
    | SyncToCheck
    | -- | 受け入れた Manifest の番号の記録を読めない
      SeenUnreadable
    | -- | 中断で残った一時ファイル
      Leftover Text
    | RemoveLeftovers
    | CheckLimits
    | NoLock
    | -- | 解除したロックのプロセス・端末・取得日時
      LockReleased Text Text Text
    | -- | バックアップ：書いたフォルダ・オブジェクトの数・Tx の数
      BackupWritten Text Int Int
    | -- | 含めなかった原本の数
      OriginalsLeft Int
    | BackupHandling
    | -- | 照合したオブジェクトの数
      BackupIntact Int
    | -- | 復元：フォルダ・Tx の数
      Restored Text Int
    | RestoredMatches
    | RestoredDiffers
    | RegisterBeforeSync
    | BookUnreadable
    | NotABookFolder Text
    | OriginalsNotSupported
    | AlreadyThere Text
    | NotABackupFolder Text Text
    | BackupMismatch
    | MissingItem Text
    | AlteredItem Text
    | UnlistedItem Text
    | LinkedItem Text
    | ForeignBookIdentity
    | RestoredBookUnreadable
    | MaintenanceFailed Text
    deriving stock (Eq, Show)


maintenanceText :: Language -> MaintenanceMessage -> Text
maintenanceText lang = \case
    BookChecked txs tips -> bookChecked loc tips txs
    NoBookYet -> noBookYet loc
    IntegrityErrors names -> integrityErrors loc names
    ViewOnly -> viewOnly loc
    PendingTxs n -> pendingTxs loc n
    UnreachableTxs n -> unreachableTxs loc n
    RolledBack now before -> rolledBack loc now before
    SyncToCheck -> syncToCheck loc
    SeenUnreadable -> seenUnreadable loc
    Leftover path -> leftover loc path
    RemoveLeftovers -> removeLeftovers loc
    CheckLimits -> checkLimits loc
    NoLock -> noLock loc
    LockReleased pid peer since -> lockReleased loc peer pid since
    BackupWritten path objects txs -> backupWritten loc path objects txs
    OriginalsLeft n -> originalsLeft loc n
    BackupHandling -> backupHandling loc
    BackupIntact n -> backupIntact loc n
    Restored dir txs -> restored loc dir txs
    RestoredMatches -> restoredMatches loc
    RestoredDiffers -> restoredDiffers loc
    RegisterBeforeSync -> registerBeforeSync loc
    BookUnreadable -> bookUnreadable loc
    NotABookFolder path -> notABookFolder loc path
    OriginalsNotSupported -> originalsNotSupported loc
    AlreadyThere path -> alreadyThere loc path
    NotABackupFolder path reason -> notABackupFolder loc path reason
    BackupMismatch -> backupMismatch loc
    MissingItem path -> missingItem loc path
    AlteredItem path -> alteredItem loc path
    UnlistedItem path -> unlistedItem loc path
    LinkedItem path -> linkedItem loc path
    ForeignBookIdentity -> foreignBookIdentity loc
    RestoredBookUnreadable -> restoredBookUnreadable loc
    MaintenanceFailed reason -> maintenanceFailed loc reason
    where
        loc = localeOf lang
