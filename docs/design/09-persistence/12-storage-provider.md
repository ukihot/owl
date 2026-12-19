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

## 9.12.4. ローカルでの操作例

帳簿のフォルダで実行する。他の場所からは各コマンドに `--book DIR` を付ける。

```sh
owl evidence add invoice.pdf --electronic --date 2026-04-01 --amount 12800 --counterparty "株式会社サンプル"
owl storage list
owl storage verify
owl evidence search --from 2026-04-01 --to 2026-04-30 --min 10000 --max 20000 --counterparty サンプル
owl cache rebuild
owl compliance export --from 2026-04-01 --to 2026-04-30 --out inspection-april
```

- 取込で指定する日付、円単位の整数金額、書類に記載された取引先名は利用者が確認した値として記録する。日付と金額の範囲は両端を含む。単一の値は `--date`、`--amount` で指定できる。
- 既定の保存先は帳簿直下の `originals/`。初回取込で登録する。外付けディスクは `owl storage add external DIR` で登録し、取込・検証・出力時に `--disk DIR` で接続先を指定する。登録済みの保存先の識別情報を照合し、一致しない保存先は到達不能として扱う。パスは正本に記録しない。`owl check` は既定のフォルダの未参照原本を報告する。
- `owl compliance export` は期間と出力先を表示し、端末で `yes` を受け取ってから新しいフォルダを作る。`index.csv` と `index.txt`、照合した原本（`originals/`）は平文なので出力先のアクセス権に注意する。期間を判断できない証憑は未確認として一覧に載せ、原本は出力しない。未取得・不一致の行は一覧の `verification` 列と標準エラーの行番号（データの先頭が 1）で確認できる。失敗があれば終了コードは 0 以外になる。
- 検索結果は保存の運用の申告と記録済みの評価を区別する。原本の最新の観測には日時と経過時間を付け、現在のアクセス可否は検証するまで未確認とする。

## 9.12.5. NAS・S3 互換・保存先の走査（Phase 13）

- NAS は OS がマウントした SMB・NFS のフォルダをローカルと同じ読み書きで扱う。保存先の同一性は方式・サーバー・共有名から作り、マウント先のパスは同一性に含めない（端末ごとにマウント先が違っても同じ保存先）。登録時にマウント先へ `.owl-storage-id` マーカー（同一性の値だけ）を書き、読み書きの前にマーカーが一致するか確かめる。マウントされていないフォルダは作らず、別の共有を指すマーカーは上書きしない。NAS の認証は OS のマウントに任せ、owl は NAS の認証情報を受け取らない。登録済み NAS のマウント先へ取り込んだ原本は、その NAS の所在として記録する。
- S3 互換・R2 は Haskell の HTTP クライアント（SigV4 署名）で扱う。同一性はエンドポイント・リージョン・バケット・prefix から作り、認証情報を含めない。認証情報は OS の資格情報ストアに保存し、Tx・Manifest・ログ・平文設定に書かない。登録時は環境変数で受け取り、資格情報ストアへ移す。原本は原本ごとの鍵で暗号化し、その鍵を EEK で包装して一緒に置く（形式は `OWLSEAL1`。証憑・成果物の ID を AAD に束縛し、別の証憑への移し替えは復号できない）。置く操作は利用者の明示的な要求（`owl storage put`）だけで行い、自動複製はしない。置いた後は読み直して復号とハッシュを照合し、それから所在と検証を記録する。バージョン管理などの保持機能は、応答で確かめられた場合だけ確認済みとし、確かめられなければ未確認のままにする（ST5）。削除・移動の操作は持たない。
- HTTPS のエンドポイントは、証明書検証を含む TLS 輸送が用意できるまで未対応として拒否する。平文 HTTP へ黙って落とさない。平文 HTTP は、原本が暗号化されていることと、信頼できる範囲のエンドポイントであることを前提とする。
- 接続設定（NAS の方式・サーバー・共有名・マウント先、S3 のエンドポイント・リージョン・バケット・prefix）は端末ローカル状態（`.owl/state/storage-providers.json`）に保存し、同期しない。認証情報は含めない。壊れた設定ファイルは空として扱わず失敗にする。
- 保存先の走査は hushway が候補の列挙とハッシュ計算を行い（9.9.4 の `ScanStorage`／`ScanResult`）、owl が担当の判定・候補の絞り込み・同一性の確定を行う（6.21.5）。hushway には候補の場所・大きさ・ハッシュだけが流れ、平文の中身・鍵は渡さない。走査には件数・深さ・全体ハッシュの大きさの上限があり、上限で打ち切った場合は打ち切りとして示し、全体を走査したことにはしない。シンボリックリンクは辿らない。全体のハッシュが一致して特定できた原本だけ、所在（封をした相対パス）と検証を一つの Tx で記録する。発見した所在は正規名でない場所でも、相対パスとして厳しく確かめ、保存先の外へ出るシンボリックリンクを弾いてから検証で読む。
