# 6.3. Evidence（証憑）

証憑（Evidence）は、取引や会計処理を裏付ける業務上の証拠である。論理的な証憑（Evidence）、取得した原本（OriginalArtifact）、会計情報との関連（EvidenceLink）、証憑が存在しない理由（EvidenceWaiver）をこのコンテキストに置く。保存義務は Preservation（6.20）、原本の所在は Storage（6.21）が持つ。

## 6.3.1. ライフサイクル

```
Acquire（取得）→ Identify（記載事項）→ Classify（保存区分。6.20）→ 保存義務の評価（6.20）
  → Preserve（原本の保存。6.21）→ Verify（検証。6.21）→ Associate（関連付け）
  → 税務上の判定（6.16）→ 保存の監視（6.20）→ Retrieve and Prove（提示。6.20.8）
```

取得の処理に OCR や形式の変換を混ぜない。原本の取得と、記載事項の抽出・確認は別のコマンドとする。

## 6.3.2. Evidence 集約

```haskell
data Evidence = Evidence                       -- 集約ルート。構成子は非公開
  { evidenceId :: Id 'KEvidence
  , document :: BusinessDocument
  , artifacts :: NonEmpty OriginalArtifact     -- 子エンティティ。先頭が最初に取得した原本
  , status :: Active | Superseded (Id 'KEvidence) Reason | Withdrawn Reason }

data BusinessDocument = BusinessDocument
  { kind :: DocumentKind
  , fields :: DocumentFields Extracted          -- 自動で抽出した値
  , confirmed :: Maybe (DocumentFields Confirmed) }   -- 利用者が確認した値（FR-EVD-010）

data DocumentKind
  = Invoice | Receipt | CreditNote | DebitNote | DeliveryNote | Contract | PurchaseOrder
  | BankStatement | CardStatement | PaymentNotice | OtherBusinessDocument Text

data DocumentFields s = DocumentFields
  { transactionDate :: Maybe Day, issueDate :: Maybe Day
  , amount :: Maybe Money, counterparty :: Maybe Text
  , issuer :: Maybe Text, recipient :: Maybe Text
  , registrationNumber :: Maybe Text }        -- 適格請求書発行事業者の登録番号（記載のまま）

data OriginalArtifact = OriginalArtifact       -- 子。Evidence のメソッドでだけ作る
  { artifactId :: Id 'KArtifact
  , contentHash :: ContentHash                 -- アルゴリズム ID と版を持つ（5.2）。SHA-256
  , size :: Integer, mediaType :: Text
  , originalName :: Text                       -- 識別子にしない
  , acquisition :: Acquisition }

data Acquisition = Acquisition
  { method :: AcquisitionMethod, acquiredAt :: UTCTime
  , acquiredBy :: Actor, source :: Maybe Text }

data AcquisitionMethod
  = ElectronicTransaction | EmailAttachment | EmailBody | WebDownload | EInvoice
  | PaperOriginal | ScannedPaper | ManualImport | ExternalSystemImport | OtherAcquisition Text
```

- **識別**：証憑は Evidence ID だけで識別する。ファイル名・保存先のパスを識別子にしない。所在が変わっても ID は変わらない（FR-EVD-002）。
- **原本と派生データ**：`OriginalArtifact` は取得したままのバイト列を指す。OCR の結果・サムネイル・プレビュー・抽出テキスト・形式を変換したデータは派生データとして Evidence の外（読み取り側の索引、9.13）に置き、原本と置き換えない（FR-EVD-009）。
- **抽出値と確認値**：`fields` は抽出した値、`confirmed` は利用者が確認した値で、型の段階（`Extracted` / `Confirmed`）で区別する。検索・税務調査向けの出力・法定保存の評価は確認値を優先し、抽出値しかない項目は「未確認」と表示する。
- **取得経路**：保存区分の判定（6.20.2）の入力になる。拡張子やメディアタイプだけで保存区分を決めない。

## 6.3.3. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| E1 | 同じ内容のハッシュ（同じアルゴリズム）の原本は帳簿内に一つ。再登録は `E-EVD-001 DuplicateEvidence { existing }` を返す。メッセージでは「同じファイル」であり「業務上の同じ書類」とは断定しない | FR-EVD-002 |
| E2 | 原本のバイト列は置換できない。訂正版は新しい証憑として登録し、`Supersedes` で旧証憑と関係付ける | FR-EVD-006, FR-EVD-009 |
| E3 | 誤登録の証憑は `Withdrawn` にできるが、関連付けと原本は残る | FR-EVD-006 |
| E4 | 原本の完全性（存在とハッシュの一致）は、検証の記録（6.21.4）として保存する。過去の検証の成功を現在の状態としない | FR-EVD-003, FR-EVD-008 |
| E5 | `Superseded`・`Withdrawn` の証憑には新たに関連付けできない | FR-EVD-006 |
| E6 | 確認値の訂正は新しい確認として記録し、以前の確認値を残す | FR-EVD-010 |
| E7 | 訂正・取下げ・関連付けの解除・Waiver の宣言は、保存義務（6.20）を終了させない | FR-PRS-007 |
| E8 | 異なるアルゴリズムのハッシュどうしで E1 を判定しない | DR-052 |

## 6.3.4. 関連付け（EvidenceLink）

```haskell
data EvidenceLink = EvidenceLink
  { linkId :: Id 'KLink, subject :: EntityRef, evidence :: Id 'KEvidence
  , note :: Maybe Text, status :: Active | Revoked Reason }
```

- 一つの証憑を複数の対象に、一つの対象に複数の証憑を関連付けられる（FR-EVD-004）。
- 対象は経済的事実、会計判断、仕訳、期首残高、照合、経済的資源、評価判断、税務上の判定、他の証憑。
- 関連付けの取消は `Revoked` として残す（FR-TRC-005）。会計記録の訂正と原本の削除を連動させない。

## 6.3.5. 証憑の充足状態（Waiver）

```haskell
data EvidenceWaiver = EvidenceWaiver
  { subject :: EntityRef
  , kind :: NotRequired           -- 証憑が不要と判断した
          | Unavailable           -- 調査の結果、入手できない・存在しない
          | NotYetObtained        -- まだ入手していない
          | Lost                  -- 紛失した
          | LegalExceptionApplied LegalRuleRef   -- 法令上の例外を適用した（規則と版を参照）
  , reason :: Reason, basis :: Maybe Text
  , status :: Active | Revoked Reason }

evidenceStatus :: EntityRef -> BookState -> EvidenceStatus
data EvidenceStatus = Evidenced [Id 'KEvidence] | Waived EvidenceWaiver
                    | Missing | NotApplicable
```

- 証憑要求の対象（方針で定義。既定値は付録B）：確定した手動記録の経済的事実、期首残高仕訳、手動仕訳。取込由来の経済的事実は、取込元 CSV（取込時に自動で証憑登録される）を証憑とみなす。
- 未登録（`Missing`）と各宣言を区別する（FR-EVD-007, FR-TRC-025）。システムは存在しない証憑を補完しない（3.3）。
- 証憑が関連付けられた記録に Waiver は付けられない。同じ対象への有効な Waiver の重複も許さない。
- Waiver は保存義務の免除を意味しない（E7）。

## 6.3.6. コマンドとイベント

| コマンド | イベント | 内容 |
| --- | --- | --- |
| `AcquireEvidence` | `EvidenceAcquired` | 証憑と最初の原本を作る。ハッシュ・サイズ等は Infrastructure が計算して渡す。原本の保存（6.21）と同じ Tx |
| `RegisterEvidence` | `EvidenceAcquired` | `AcquireEvidence` の簡易な入口（取得経路 `ManualImport`、保存区分は未分類） |
| `RecordDocumentFields` | `DocumentFieldsExtracted` | 抽出した記載事項 |
| `ConfirmDocumentFields` | `DocumentFieldsConfirmed` | 利用者が確認した記載事項 |
| `SupersedeEvidence` | `EvidenceSuperseded` | 訂正版との関係 |
| `WithdrawEvidence` | `EvidenceWithdrawn` | 取下げ（理由必須） |
| `LinkEvidence` / `UnlinkEvidence` | `EvidenceLinked` / `EvidenceUnlinked` | 関連付けとその取消 |
| `WaiveEvidence` / `RevokeWaiver` | `EvidenceWaived` / `WaiverRevoked` | 証憑が存在しない理由の宣言とその取消 |

## 6.3.7. テスト観点

- 同一ファイルの二重登録で既存 ID が返る（E1）。異なるアルゴリズムのハッシュは比較しない（E8）。
- 原本を置き換えるコマンドが存在しない。訂正版は別の証憑になり、元の原本が残る（E2）。
- 子エンティティ（原本）を集約ルート経由でしか作成できない。
- 抽出値だけの項目が確認済みとして扱われない（E6）。
- 不要宣言・入手不能・未入手・紛失・法令上の例外・未登録が区別され、どれも保存義務を終わらせない（E7）。
- 証憑が関連付けられた記録が存在するだけで、原本の存在を確認済みとしない（FR-EVD-008）。
