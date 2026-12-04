# 9.12. Storage Provider

保存先への実際の読み書きは Infrastructure のアダプタが行い、結果を事実としてドメイン（6.21）に渡す。保存先（Storage）と通信（Network）を混同しない。

## 9.12.1. アダプタ

```haskell
data StorageAdapter = StorageAdapter
  { capabilities :: Set StorageOperation
  , readObject  :: EncryptedLocator -> IO (Either StorageError ByteString)
  , writeObject :: ArtifactName -> ByteString -> IO (Either StorageError Locator)
  , statObject  :: Locator -> IO (Either StorageError ObjectStat)
  , checkAvailability :: IO Availability
  , checkRetention :: Maybe (Locator -> IO RetentionCheck) }

data StorageError
  = ProviderUnreachable | PermissionDenied | ObjectMissing | StorageFull
  | UnsupportedOperation StorageOperation | ProviderFailure Text
```

| 保存先 | 優先度 | アダプタ |
| --- | --- | --- |
| ローカルディスク・外部ディスク | P0 | Haskell（`directory`）。識別はボリュームの識別子とルートからの相対パス |
| NAS（SMB・NFS） | P1 | OS がマウントしたものをローカルと同じアダプタで扱い、サーバー・共有の識別情報を別に持つ |
| S3 互換・R2 | P1 | Haskell の HTTP クライアント。認証情報は OS の資格情報ストア |
| 他の端末が保管するもの | P1 | 9.11.8 |

- アダプタが対応しない操作は `UnsupportedOperation` を返し、ドメインは `NotPerformed` として記録する（ST2）。
- 保存先の停止・到達不能・権限不足は `InfrastructureError` として示し、記帳を止めない。

## 9.12.2. 原本の取込

```
1. 原本のファイルを読み、ContentHash（sha256/evidence/1）を計算する
2. 既定の保存先に一時名で書き、ディスクへ同期し、内容を読み直してハッシュを照合し、名前を変える
   （保存先の中の名前は Evidence ID と Artifact ID から作る。元のファイル名は記載事項として持つ）
3. AcquireEvidence・LocationRegistered・EvidenceVerified（ContentHashVerified）を一つの Tx で記録する（9.5）
```

- 元のファイルは変更しない。
- 手順 2 の後、手順 3 の前に中断した場合、保存先に Tx から参照されない原本が残る。`owl check` で報告し（CHK-STG-03）、同じ原本を再び取り込むときに再利用する。自動では削除しない。
- 暗号化を求める保存先（S3 互換等。登録時に選ぶ）には、EEK で包装した原本ごとの鍵で暗号化して置く。ローカルディスクには、利用者が開けるよう取得したままの形で置く（OS のディスク暗号化との併用を推奨する、NFR-SEC-008）。

## 9.12.3. 検証

`owl storage verify [--evidence EVD-…] [--storage <id>]` は、所在ごとに存在・読取・ハッシュを確かめ、`EvidenceVerified` と `AvailabilityObserved` を記録する。結果は時刻と組で持ち、過去の成功を現在の状態として表示しない（ST4）。大量の原本の検証は進捗を表示し、中断しても検証済みの記録は残る（NFR-PRF-004）。
