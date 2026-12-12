-- | 文言：帳簿の検査・ロックの解除・バックアップ・復元（設計書 9.4・9.5.3・9.14、UX-019）。
module Interface.Catalog.Book.Maintenance
    ( MaintenanceMessage (..)
    , maintenanceText
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Interface.Catalog.Language (Language (..))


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
maintenanceText = \case
    English -> \case
        BookChecked txs tips ->
            "The book was read and replayed: " <> T.show txs <> " transactions, " <> T.show tips <> " tip(s)."
        NoBookYet -> "This folder has no book yet."
        IntegrityErrors names -> "Error: the stored records do not match the manifest: " <> names
        ViewOnly -> "The book can be viewed but not changed until it is restored from a backup or another device."
        PendingTxs n ->
            "Info: "
                <> T.show n
                <> " transaction(s) were saved before the manifest was updated; the next save includes them."
        UnreachableTxs n -> "Warning: " <> T.show n <> " stored transaction(s) are not part of the book and were left out."
        RolledBack now before ->
            "Warning: this device's manifest is number "
                <> T.show now
                <> ", older than number "
                <> T.show before
                <> " seen before. The book folder may have been replaced by an older copy."
        SyncToCheck -> "Compare with another device or a backup."
        SeenUnreadable ->
            "Warning: the record of manifest numbers seen on this device is unreadable, so a rollback of the book folder cannot be detected."
        Leftover path -> "Warning: a file left by an interrupted save: " <> path
        RemoveLeftovers -> "It is not a record. Delete it after checking."
        CheckLimits ->
            "Note: every stored object was decrypted and its signature verified. Someone with the keys can still rewrite the book, and deleting or rolling back the whole folder is only detected against this device's record or a backup."
        NoLock -> "The book is not locked."
        LockReleased pid peer since -> "Released the lock of process " <> pid <> " on device " <> peer <> " taken at " <> since <> "."
        BackupWritten path objects txs ->
            "Backup written to "
                <> path
                <> ": "
                <> T.show objects
                <> " objects, "
                <> T.show txs
                <> " transactions."
        OriginalsLeft n ->
            "Not included: "
                <> T.show n
                <> " evidence original(s). They stay where they are stored; back them up separately."
        BackupHandling ->
            "The stored objects in the backup are encrypted and signed, but it also contains the recovery package; keep it as private as the book."
        BackupIntact n -> "The backup matches its manifest: " <> T.show n <> " objects."
        Restored dir txs -> "Restored " <> T.show txs <> " transactions to " <> dir <> " and replayed them."
        RestoredMatches -> "The restored book matches the book at the time of the backup."
        RestoredDiffers -> "Error: the restored book does not match the book at the time of the backup."
        RegisterBeforeSync -> "Register this device again before syncing the restored book."
        BookUnreadable -> "The book cannot be read, so nothing was backed up."
        NotABookFolder path -> "Not a book folder (owl.toml is missing): " <> path
        OriginalsNotSupported ->
            "--with-originals needs a storage provider, which this OWL does not have yet. Nothing was written."
        AlreadyThere path -> "Already exists and is not overwritten: " <> path
        NotABackupFolder path reason -> "Not a readable backup: " <> path <> " (" <> reason <> ")"
        BackupMismatch -> "The backup does not match its manifest:"
        MissingItem path -> "missing: " <> path
        AlteredItem path -> "altered: " <> path
        UnlistedItem path -> "not listed: " <> path
        LinkedItem path -> "a link to another place (not followed): " <> path
        ForeignBookIdentity -> "owl.toml names another book"
        RestoredBookUnreadable -> "The restored book cannot be read:"
        MaintenanceFailed reason -> "The files could not be read or written: " <> reason
    Japanese -> \case
        BookChecked txs tips -> "帳簿を読み込み、再生しました：Tx " <> T.show txs <> " 件、末端 " <> T.show tips <> " 件。"
        NoBookYet -> "このフォルダにはまだ帳簿がありません。"
        IntegrityErrors names -> "Error：保存された記録が Manifest と一致しません：" <> names
        ViewOnly -> "バックアップか他の端末から復元するまで、照会だけができ、変更はできません。"
        PendingTxs n -> "Info：Manifest の更新の前に保存された Tx が " <> T.show n <> " 件あります。次の保存で含めます。"
        UnreachableTxs n -> "Warning：帳簿に含まれない Tx が " <> T.show n <> " 件あり、除外しました。"
        RolledBack now before ->
            "Warning：この端末の Manifest は "
                <> T.show now
                <> " 番で、以前に見た "
                <> T.show before
                <> " 番より古いものです。帳簿のフォルダが古い複製で置き換えられた可能性があります。"
        SyncToCheck -> "他の端末かバックアップと照らし合わせてください。"
        SeenUnreadable -> "Warning：この端末で受け入れた Manifest の番号の記録を読めないため、帳簿のフォルダの巻き戻しを検出できません。"
        Leftover path -> "Warning：中断した保存の残骸があります：" <> path
        RemoveLeftovers -> "記録ではありません。確かめてから削除してください。"
        CheckLimits -> "注：保存オブジェクトはすべて復号し、署名を検証しました。鍵を持つ人は帳簿を書き換えられますし、フォルダ全体の削除・巻き戻しは、この端末の記録やバックアップとの照合でしか検出できません。"
        NoLock -> "帳簿はロックされていません。"
        LockReleased pid peer since -> "プロセス " <> pid <> "（端末 " <> peer <> "、" <> since <> " に取得）のロックを解除しました。"
        BackupWritten path objects txs -> "バックアップを書きました：" <> path <> "（オブジェクト " <> T.show objects <> " 件、Tx " <> T.show txs <> " 件）"
        OriginalsLeft n -> "含めていないもの：証憑の原本 " <> T.show n <> " 件。保存先にあるので、別にバックアップしてください。"
        BackupHandling -> "バックアップ内の保存オブジェクトは暗号化・署名されていますが、復旧パッケージも含むため、帳簿と同じように管理してください。"
        BackupIntact n -> "バックアップは目録と一致しています：オブジェクト " <> T.show n <> " 件。"
        Restored dir txs -> "Tx " <> T.show txs <> " 件を " <> dir <> " に復元し、再生しました。"
        RestoredMatches -> "復元した帳簿は、バックアップした時点の帳簿と一致しています。"
        RestoredDiffers -> "Error：復元した帳簿が、バックアップした時点の帳簿と一致しません。"
        RegisterBeforeSync -> "復元した帳簿を同期する前に、この端末を登録し直してください。"
        BookUnreadable -> "帳簿を読めないため、バックアップしていません。"
        NotABookFolder path -> "帳簿のフォルダではありません（owl.toml がありません）：" <> path
        OriginalsNotSupported -> "--with-originals には保存先（Storage Provider）が必要ですが、この OWL にはまだありません。何も書いていません。"
        AlreadyThere path -> "既にあるため、上書きしていません：" <> path
        NotABackupFolder path reason -> "読めるバックアップではありません：" <> path <> "（" <> reason <> "）"
        BackupMismatch -> "バックアップが目録と一致しません："
        MissingItem path -> "ない：" <> path
        AlteredItem path -> "変わっている：" <> path
        UnlistedItem path -> "目録にない：" <> path
        LinkedItem path -> "別の場所へのリンク（辿らない）：" <> path
        ForeignBookIdentity -> "owl.toml が別の帳簿を指しています"
        RestoredBookUnreadable -> "復元した帳簿を読めません："
        MaintenanceFailed reason -> "ファイルを読み書きできませんでした：" <> reason
