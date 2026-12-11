# 5. 共有カーネル

## 5.1. 金額

```haskell
data Currency = JPY                          -- 初期対応は日本円のみ（4.2）
  deriving (Eq, Ord, Show, Bounded, Enum)

data Money = Money { currency :: Currency, minor :: Integer }   -- 最小通貨単位の整数
newtype Positive = Positive Money             -- 0 より大きい金額。仕訳明細・消込金額に使う

mkPositive :: Money -> Maybe Positive
plus       :: Money -> Money -> Either CurrencyMismatch Money
minorUnits :: Currency -> Int                -- JPY = 0

data RoundingMode = Down | Up | HalfUp | HalfEven
data RoundingTrace = RoundingTrace { exact :: Rational, rounded :: Integer, mode :: RoundingMode }
roundMoney :: RoundingMode -> Currency -> Rational -> (Money, RoundingTrace)
```

| 決定 | 内容 | 要件 |
| --- | --- | --- |
| 精度 | 金額は最小通貨単位の `Integer` で保持する。浮動小数点数をドメイン層で使用しない（12.5 の静的確認で禁止）。 | DR-001 |
| 通貨 | すべての金額は通貨を持つ。通貨の異なる加算は型付きエラーで拒否する。 | DR-002, INV-017 |
| 未対応通貨 | 入力境界（CLI・CSV 正規化）で ISO 4217 コードを解釈し、`JPY` 以外は `E-SHR-001 UnsupportedCurrency` とする。読み飛ばさない。 | DR-003 |
| 端数処理 | 中間計算は `Rational` で行い、確定時に一度だけ丸める。丸めの方式・丸め前の値・差額を `RoundingTrace` として計算結果に残す。 | DR-004, FR-TRC-014 |
| 符号 | 仕訳明細は「借方/貸方」＋「正の金額」で表し、符号付き金額を使わない。観測情報（銀行明細）は入金を正、出金を負とする符号付き金額で表す。 | FR-JNL-004 |
| 表示 | 桁区切り・通貨表記は Interface 層の責務とし、ドメインは数値のみを扱う。 | NFR-I18-003 |

多通貨（P2）の拡張点：`Currency` の構成子追加と、換算判断（Decision の一処理区分）の追加で対応する。`plus` は通貨不一致を常に拒否し続ける。

## 5.2. 識別子

```haskell
data Kind = KEvidence | KArtifact | KImport | KObservation | KFact | KPolicy | KDecision
          | KJournal | KClearing | KReconciliation | KClose | KReport
          | KAccount | KResource | KTx | KBook | KLink
          | KOffice | KCounterparty | KSubaccount | KJournalTemplate
          | KDimension | KDimensionValue | KDepartment       -- 6.24（P1）
          | KRecurring | KBudget | KAllocation | KSandbox     -- 6.24（P1・P2）
          | KAssessment                                  -- 評価判断（6.17）
          | KTaxpayer | KTaxAssessment                   -- 6.18, 6.16
          | KObligation | KPreservationRecord | KCompliance   -- 6.20
          | KLocation | KVerification                    -- 6.21
newtype Id (k :: Kind) = Id UUID            -- UUIDv7（DEC-006）。幽霊型で種別の取り違えを型で防ぐ
data LineRef = LineRef (Id 'KJournal) Int   -- 仕訳明細：仕訳 ID ＋ 明細番号（1 始まり）
```

表示形式は「種別接頭辞 - UUID の末尾 8 桁（16 進小文字）」とする。

| 種別 | 接頭辞 | 表示例 |
| --- | --- | --- |
| 帳簿 | BOOK | BOOK-71e0b4c2 |
| 勘定科目 | AC | AC-0d4e91aa（利用者は科目コードで指定する） |
| 証憑 | EVD | EVD-5b7c20d9 |
| 原本 | ART | ART-2c91e0f4 |
| 取込 | IMP | IMP-c81f3a06 |
| 観測情報 | OBS | OBS-9e2a4410 |
| 経済的事実 | EVT | EVT-2f6b8d13 |
| 会計方針 | — | 利用者可読なスラッグ＋版（`owl-jp-ifrs-oriented@1`） |
| 会計判断 | DEC | DEC-a4c9e7f2 |
| 仕訳 | JE | JE-3f9a2c71 |
| 仕訳明細 | JE-…/n | JE-3f9a2c71/2 |
| 消込 | CLR | CLR-6d0e5b38 |
| 照合 | REC | REC-b25f7c94 |
| 締め | CLS | CLS-48a1d06e（参照名は `close/2027-01`、6.14.1） |
| 確定報告 | RPT | RPT-e7c3109b（参照名は `report/…`、6.14.1） |
| 評価判断 | ASM | ASM-7d20c3e1 |
| 関連付け | LNK | LNK-1a8f62dd |
| 経済的資源 | AST | AST-8c4b2e57 |
| 拠点 | OFF | OFF-6d3c9a21 |
| 分析軸 | DIM | DIM-2b7e40c5 |
| 分析軸の値 | DVL | DVL-8f13a6d2 |
| 部門 | DPT | DPT-4c91e7b0 |
| 定期取引 | RCR | RCR-a03f5d18 |
| 予算（P2） | BUD | BUD-71c2e9a4 |
| 配賦規則（P2） | ALC | ALC-5e8b0f37 |
| 仮想帳簿 | SBX | SBX-c6d40a92 |
| 取引先 | CP | CP-9a21d3c6 |
| 補助科目 | SUB | SUB-1f62a8c4 |
| 仕訳辞書 | TPL | TPL-3c84b1e7 |
| トランザクション | TX | TX-f03d9a1c |
| 納税者 | TXP | TXP-4e8b21a0 |
| 税務判定 | TAX | TAX-c3a90f17 |
| 保存義務 | OBL | OBL-81d2e6b4 |
| 保存措置 | PRS | PRS-0f6c3a92 |
| 法定保存の評価 | CMP | CMP-a7e41d08 |
| 所在 | LOC | LOC-93b0c5e2 |
| 検証の記録 | VRF | VRF-6e2d10af |
| 組織・端末・保存先 | ORG・PEER・STG | PEER-1a2b3c4d |

決定事項：

- **生成方式**：UUIDv7（48 ビットのミリ秒時刻＋OS 乱数）とする。生成は Infrastructure（時計と `entropy`）で行い、ドメインには `IdSupply`（無限列）として渡す。帳簿内での一意性は decide で確認する。
- **表示に末尾 8 桁を使う理由**：UUIDv7 の先頭は時刻であり、同じ時期に作った情報どうしで一致するため、短縮表示に向かない。末尾は乱数部である。帳簿内で末尾 8 桁が衝突した場合は、衝突した識別子に限り表示桁を増やす。
- **時刻部を順序の根拠にしない**：変更の順序は Tx DAG の親子関係（9.3）だけで決まる（DR-013）。
- **連番を使わない理由**：複数の端末で独立に採番すると衝突するため（DR-013, FR-DST-004）。表示順や件数から識別子を導出しない（UX-015）。
- **再利用しない**：取消・訂正・下書き破棄の後も識別子を再利用しない。
- **入力**：完全な UUID、`接頭辞-末尾8桁`、または末尾 6 桁以上で一意に定まる省略形を受け付ける。曖昧な場合は候補を列挙してエラーとする。
- **復号時の検証**：識別子は UUID 形式として検証する。ファイル名には UUID だけを使うため、これがパス走査の防止にもなる（NFR-SEC-004, NFR-SEC-014）。
- **保存オブジェクトの ID**：Envelope の `objectId` は UUIDv7 で、内容のハッシュから導かない（DR-053, 9.2.2）。エンティティの識別子とは別の名前空間である。
- **統合 Tx の ID**：例外として、親の集合と統合規則の版から決定論的に導く UUIDv8 とする（9.3.3）。

同一性（DR-022）は識別子ではなく、性質ごとの自然キーで判定する。

| 対象 | 同一性の基準 |
| --- | --- |
| 証憑 | 利用者の確認。原本の `ContentHash`（`sha256/evidence/1`）の一致は重複の候補を示すだけで、業務上の同一の書類とは断定しない（DEC-006, 6.3） |
| 取込 | 取込元ファイルの SHA-256 ＋ プロファイル内容のハッシュ |
| 観測情報 | 指紋（6.4.2） |
| 経済的事実 | 利用者の確認（観測情報との Identifies 関係）。自動判定しない |
| 転記 | 転記キー（6.8.3） |
| 確定報告 | 報告仕様 ＋ 基準 Tx |

## 5.3. 日付と時刻

| 型 | 内容 | 要件 |
| --- | --- | --- |
| `Day`（time パッケージ） | 会計日・発生日・決済日等の会計上の日付。タイムゾーンを持たない。 | DR-010 |
| `UTCTime` | 記録日時。Tx に置く。端末の時計によるもので、順序の根拠にしない。表示時に利用者のタイムゾーンへ変換する。 | DR-011, DR-012 |
| `PeriodId` | `2027-01` 形式の月次期間識別子 | FR-PRD-002 |
| `FiscalYearId` | 開始年による `FY2027` 形式 | FR-PRD-001 |
| `TaxPeriodId` | 課税期間の識別子（`TP2027` 等。会計年度とは別の概念） | FR-TXP-002 |
| `KnownOn` | 情報を知った日（利用者の申告、または記録日を既定とした旨） | FR-HIS-014, 6.17.2 |

```haskell
data FactDates = FactDates
  { occurredOn :: Day, contractedOn, invoicedOn, settledOn, availableOn :: Maybe Day }
```

変更の順序は Tx DAG の親子関係で決まり、記録日時では決めない（DR-013）。記録日時は表示と監査のための情報である。

## 5.4. 主体と理由

```haskell
data Actor = User ActorClaim           -- 利用者：名乗り・登録した利用者・本人確認済み（6.25.2）
           | System Process            -- 例：取込処理による重複判定
           | Rule RuleRef              -- 判断規則と方針の版（P1。DEC-016, 6.7.5）
newtype Reason = Reason Text           -- 空文字列を許さないスマートコンストラクタ
```

主体（Actor：操作した利用者）と端末（Peer：記録した装置、6.22）、組織（Organization）、納税者（Taxpayer）は別の概念であり、互いに置き換えない。Tx は Actor と Peer の両方を持つ。

利用者の主体は、名乗り（`Declared`）・登録した利用者（`Registered`）・本人確認済み（`Approved`）を区別し、本人確認のないものを本人確認済みとして表示しない（6.25、AU6）。

理由を必須とする操作：確定済み情報の訂正・取消・改訂、消込の取消、期間の再開、警告の承認、証憑不要宣言、方針の改訂、帳簿設定の変更、手動仕訳、認識しない判断、方針外の処理（手動判断）。

## 5.5. 参照と関係種別

```haskell
data EntityRef
  = REvidence (Id 'KEvidence) | RImport (Id 'KImport) | RObservation (Id 'KObservation)
  | RFact (Id 'KFact) | RPolicy PolicyRef | RDecision (Id 'KDecision)
  | RJournal (Id 'KJournal) | RLine LineRef | RClearing (Id 'KClearing)
  | RReconciliation (Id 'KReconciliation) | RClose (Id 'KClose)
  | RReport (Id 'KReport) | RFigure FigureRef | RAccount (Id 'KAccount)
  | ROffice (Id 'KOffice) | RCounterparty (Id 'KCounterparty)
  | RSubaccount (Id 'KSubaccount) | RJournalTemplate (Id 'KJournalTemplate)
  | RResource (Id 'KResource) | RAssessment (Id 'KAssessment)
  | RArtifact (Id 'KArtifact) | RLocation (Id 'KLocation) | RObligation (Id 'KObligation)
  | RCompliance (Id 'KCompliance) | RTaxpayer (Id 'KTaxpayer) | RTx (Id 'KTx)

data RelationKind
  = EvidencedBy | ObservedFrom | Identifies | DerivedFrom | Recognizes | Measures
  | Settles | Allocates | Clears | ReconcilesWith | Reverses | Corrects
  | Supersedes | ContributesTo
```

関係種別は要件定義書 9.2 の 14 種をそのまま型にする。各関係の所有者と向きは 6.13.1 で定める。

## 5.6. 検証結果

```haskell
data CheckStatus = Passed | Info | Warning | Error | NotChecked | NotApplicable   -- DEC-014
data CheckResult = CheckResult
  { checkId  :: CheckId          -- CHK-*（第7章）
  , status   :: CheckStatus
  , scope    :: Scope            -- 対象期間・対象科目・対象資料（FR-CLS-005）
  , findings :: [Finding] }      -- 個々の該当事項（対象の EntityRef と説明）
```

`NotChecked` は検証を実行していないこと、`NotApplicable` は検証対象が存在しないことを表し、どちらも `Passed` と別に表示する（21.3, AC-048）。要件定義書 21.3 の「正常・警告・不整合・未検証・対象外」は、それぞれ Passed・Warning・Error・NotChecked・NotApplicable に対応し、Info は表示のみの事項を表す。総合点や進捗率は算出しない（UX-016）。

## 5.7. ドメインエラーと通知

```haskell
data DomainError = DomainError
  { code    :: ErrorCode         -- E-<CTX>-<NNN>（付録D）
  , subject :: [EntityRef]       -- 原因となった情報
  , detail  :: ErrorDetail       -- エラー種別ごとの構造化データ（金額差等）
  }
```

`DomainError` は 3.6 の三分類のうち業務上の失敗（法定保存・税務の判定の失敗を含む）だけを表す。保存・暗号・保存先・IPC・ネットワークの失敗（`InfrastructureError`）や実行時例外をこの型に入れない。

ドメインはエラーを構造化データとして返し、文言を持たない。文言・解決方法の案内は Interface 層が `ErrorCode` と `ErrorDetail` から生成する（UX-012, 11.5）。テストはエラーコードと詳細データで判定し、文言には依存しない。

## 5.8. ハッシュ

ハッシュは用途ごとに別の型（`TxDigest`・`ManifestHash`・`ObjectHash`・`ContentHash`・`ChunkHash`・`RedactionHash`）とし、アルゴリズム ID と版を持たせる。用途やアルゴリズムの違うハッシュは比較できない（DR-052）。定義は 9.2.4。
