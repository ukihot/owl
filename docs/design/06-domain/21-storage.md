# 6.21. Storage（証憑の保存先と所在）

保存先（Storage Provider）と原本の所在（Storage Location）、原本の検証（Evidence Verification）を扱う。保存先への実際の読み書きは Infrastructure（9.12）が行い、ドメインは結果を事実として受け取る。通信（Network、9.10）とは分ける。

## 6.21.1. 型

```haskell
data StorageProvider = StorageProvider        -- 集約ルート
  { storageId :: StorageId                    -- 論理識別子。パスやマウントポイントから作らない
  , providerType :: LocalFilesystem | ExternalDisk | NetworkFilesystem | ObjectStorage | PeerHosted
  , identity :: StorageIdentity               -- 種類ごとの識別情報（ボリューム ID、サーバーと共有名、エンドポイントとバケット等）。認証情報を含めない
  , capabilities :: Set StorageOperation      -- 利用できる操作
  , retentionFeatures :: [RetentionFeature]   -- Object Lock・バージョニング等（確認できたもの）
  , status :: Registered | Retired Reason }

data StorageOperation
  = ListObjects | ReadObject | WriteObject | VerifyObject | DeleteObject | MoveObject
  | GetMetadata | CheckAvailability | CheckRetention | EnumerateCandidates

data StorageLocation = StorageLocation       -- 集約ルート（原本 × 保存先ごと）
  { locationId :: Id 'KLocation
  , evidence :: Id 'KEvidence, artifact :: Id 'KArtifact
  , storage :: StorageId
  , locator :: EncryptedLocator               -- パス・オブジェクトのキー。暗号化して保存し、会計 Tx に埋め込まない
  , custodian :: Custodian                    -- 保管者（申告）
  , claimedBy :: Maybe PeerId                 -- 所在を申告した端末
  , availability :: Availability, availabilityAt :: UTCTime
  , lastVerified :: Maybe (Id 'KVerification)
  , priority :: Int
  , status :: ActiveLocation | Removed Reason }

data Availability = Claimed | Verified | Online | Offline | Unreachable | Missing | Corrupted | Unknown

data EvidenceVerification = EvidenceVerification   -- 検証の記録（追記のみ）
  { verificationId :: Id 'KVerification
  , location :: Id 'KLocation
  , kind :: MetadataRegistered | ContentHashVerified | StorageObjectExists | StorageObjectReadable
          | OriginalFormatReadable | RetentionPolicyChecked | BackupChecked | Searchable | RetrievalTested
  , verifiedAt :: UTCTime, verifiedBy :: Actor, peer :: PeerId, method :: Text
  , expectedHash :: Maybe ContentHash, observedHash :: Maybe ContentHash
  , result :: Passed | Failed FailureReason | NotPerformed Text }
```

- 一つの原本に複数の所在を持てる。所在が増えても証憑の同一性は変わらない（FR-STG-002）。
- 所在の状態は、確認した時刻と組で持つ。照会は「最終確認からの経過」を必ず示し、過去の `Verified` を現在の `Online` として見せない（FR-STG-003）。
- 端末の保有の申告（`Claimed`）と、実在の確認（`Verified`）を区別する。端末が `Offline` であることを証憑が存在しないことと同一視しない。

## 6.21.2. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| ST1 | 保存先の識別子と識別情報に、認証情報を含めない | FR-STG-001, FR-STG-007 |
| ST2 | 保存先が対応しない操作を要求した結果を、成功として記録しない（`NotPerformed`） | FR-STG-001 |
| ST3 | 所在の削除は保存義務の評価（6.20.6）を通った場合だけ | FR-PRS-007 |
| ST4 | 検証の失敗を、より古い成功で上書きしない（状態は最新の検証で決まり、時刻を持つ） | FR-STG-003 |
| ST5 | 保存先の保持機能を OWL が確認できない場合は、未確認として記録する。保存先の種類だけから法令上の適合を導かない | FR-STG-006 |
| ST6 | 同じ識別情報を持つ保存先は一つ（複数の端末が登録しても同じ Storage ID になる） | FR-STG-001 |

## 6.21.3. 初期リリースの保存先

| 種類 | 初期リリース | 備考 |
| --- | --- | --- |
| ローカルディスク・外部ディスク | P0 | 識別情報はボリュームの識別子とルートからの相対パス。ドライブ文字・マウントポイントは識別に使わない |
| NAS（SMB・NFS） | P1 | サーバー・共有・ファイルシステムの識別情報 |
| S3 互換・R2 | P1 | エンドポイント・アカウント・バケット・名前空間 |
| 他の端末が保管するもの | P1 | 端末を通じた明示的な取得（9.11.8） |

## 6.21.4. コマンドとイベント

| コマンド | イベント | 内容 |
| --- | --- | --- |
| `RegisterStorage` | `StorageRegistered` | 保存先の登録 |
| `RegisterLocation` | `LocationRegistered` | 原本の所在の登録（取得時は `AcquireEvidence` と同じ Tx） |
| `RecordVerification` | `EvidenceVerified` | 検証の記録。Infrastructure の結果を受け取る |
| `RecordAvailability` | `AvailabilityObserved` | 接続・到達の観測 |
| `RemoveLocation`（評価し直す日を取る） | `LocationRemoved` | その日の保存義務の評価（`releaseBlockers`、6.20.6）が空の場合だけ。続いていれば `ObligationActive`（E-PRS-002） |

所在・検証のイベントは、証憑のメタデータとして暗号化して端末間で同期する（FR-EVD-011）。原本そのものは同期しない。

## 6.21.5. 所在の共有と探索の分担（P1）

10 台規模の端末が同じ保存先を使う場合に、同じ内容を何度も走査しない。

- 同じ保存先は Storage ID で同一と判定する（パスの一致では判定しない）。
- 探索の担当は、署名付きの一時的な割り当て（Discovery Lease：Storage ID・担当の端末・世代・発行日時・期限・署名）で決める。期限が切れたら他の端末が引き継ぐ。Lease は性能のための仕組みであり、保存の責任者を表さない。
- 索引が古い・前回の探索が失敗した・構成が変わった・利用者が要求した・ハッシュや保存状態の再確認が必要な場合は、Lease があっても再探索を許す。
- 候補は登録済みの所在 → 既知の索引 → サイズ → メディアタイプ → 部分ハッシュ → 全体のハッシュの順に絞り込み、同一性は全体のハッシュで確定する。部分ハッシュだけで同一とはしない。

実装（Phase 12 T12-02）:

- Lease の範囲は組織・帳簿・保存先のすべてを含める。別の帳簿の Lease を流用できない。署名対象は `owl/discovery-lease/1` と各欄を長さ付きで並べたもの。期間は 60 秒〜4 時間、世代は 1 以上。
- 判定は純粋な関数で行う。最も大きい世代のうち期限内・発行が未来でない（時計のずれは 5 分まで許す）Lease だけが現在の担当を決める。同じ世代に複数の担当がいる場合はどちらも信用せず、次の世代で担当になる。自端末の Lease は残りが十分なら世代を上げずに使い続け、少なければ次の世代で更新する。期限切れ・未来発行の Lease も世代の数え上げには含める（古い世代の復活を防ぐ）。
- 告知は担当端末の署名付きで、hushway の Gossip を不透明なバイト列（1024 バイトまで）として認証済みの端末の間だけで中継する。hushway は中身を解釈しない。受け取った owl が署名・現在の Membership（失効した端末の告知は拒否）・組織と帳簿の範囲・保存先の存在を検証し、検証できた告知だけをローカル状態（`.owl/state/discovery-leases.json`、同期しない）に保存する。
- 候補の絞り込みでは、既知の項目が食い違う候補を除き、未知の項目では除かない。試す順序は上記の絞り込みの順を重みにする。同一性の確定は全体のハッシュが一致する候補がちょうど 1 つのときだけ行う。
- 実際の保存先の走査は `owl storage scan` が行う。走査の前に担当を判定し、自端末が担当なら Lease を告知してから hushway に候補の列挙とハッシュ計算をさせる（9.12.5）。他端末が担当の間は走査せず、利用者が明示的に求めた場合（`--force`）だけ再走査する。Lease の期間は 1 時間。全体のハッシュで特定できた原本だけ所在と検証を記録し、既に所在がある場合は増やさない。

## 6.21.6. テスト観点

- 保存先の停止・到達不能・権限不足・削除・破損・復旧で、状態と時刻が正しく記録される。
- 過去の検証の成功が、現在の状態として表示されない。
- 保存先を変えても証憑 ID が変わらない。
- 対応しない操作が成功として記録されない。
- 保存義務が残る所在の削除が拒否される。
