# 6.4. Ingestion & Matching（取込・同一性判定）

## 6.4.1. 基本規則

**観測情報から仕訳を直接生成しない。** 観測情報 → 経済的事実 → 会計判断 → 仕訳 の経路を必ず経る（FR-IMP-002, 3.2）。単純な取引のための一括操作（10.1）も、内部ではこの 3 つの記録を個別に作成する。

## 6.4.2. ImportBatch と Observation

```haskell
data ImportBatch = ImportBatch
  { importId :: Id 'KImport
  , source :: Id 'KEvidence           -- 取込元 CSV は自動で証憑登録する（kind = BankStatement 等）
  , profile :: ProfileRef             -- プロファイル名＋版（取込条件の再現。FR-IMP-003）
  , targetAccount :: Id 'KAccount     -- 明細の対象口座（例：普通預金）
  , coverage :: Coverage              -- 明細が対象とする期間（宣言値 or 明細日付の最小〜最大で推定）
  , result :: ImportResult }

data ImportResult = ImportResult
  { read, accepted, duplicates, needsReview, failed :: Int
  , errors :: [RowError] }            -- 行番号、原文セル、理由。黙って捨てない（FR-IMP-007）

data Observation = Observation
  { obsId :: Id 'KObservation, batch :: Id 'KImport, rowNo :: Int
  , raw :: [Text]                     -- 元の行のセル（原文を保持。FR-IMP-002）
  , normalized :: NormalizedRow       -- date, amount（符号付き）, description, counterparty?, reference?, balance?
  , fingerprint :: Sha256
  , resolution :: Resolution
  , rejected :: Set (Id 'KFact) }     -- 利用者が拒否した候補。再提示しない

data Resolution
  = Unresolved
  | Duplicate (Id 'KObservation) DuplicateBasis
  | Identified (Id 'KFact) MatchBasis Actor
  | Ignored Reason                    -- 事業と無関係等。理由必須
```

**指紋**：`sha256(対象口座, 日付, 符号付き金額, 正規化した摘要, 残高?, k)`。`k` は同一ファイル内で前項目がすべて等しい行のうち何番目か（0 始まり）。同じ日に同額の取引が二件ある場合を区別するために使う。

## 6.4.3. 取込プロファイル（DEC-009）

```haskell
data ImportProfile = ImportProfile
  { name :: Text, version :: Int
  , encoding :: Utf8 | Cp932           -- 国内銀行の CSV は Shift_JIS 系が多いため
  , delimiter :: Char, headerRows :: Int
  , date :: (Column, DateFormat)       -- 例：yyyy/MM/dd
  , amount :: Signed Column | InOut { deposit :: Column, withdrawal :: Column }
  , amountFormat :: AmountFormat       -- 桁区切り、負号表記（-, △, 括弧）
  , description :: [Column], counterparty, reference, balance :: Maybe Column }

normalizeRow :: ImportProfile -> [Text] -> Either RowError NormalizedRow   -- 純粋関数
```

- 列は列名または列番号で指定できる（FR-IMP-004：列の順序・名称）。
- バイト列から文字列への変換（文字コード）とセル分割は Infrastructure が行い、日付・金額の解釈はドメインの `normalizeRow` が行う。日付・数値の解釈は OS の地域設定を使わない（NFR-PRT-003）。
- プロファイルはイベント（`ImportProfileDefined`）として帳簿に記録し、変更は新しい版になる。取込バッチは使用した版を参照する。

## 6.4.4. 重複の判定

| 区分 | 判定 | 処理 | 要件 |
| --- | --- | --- | --- |
| 取込処理の重複 | 同一ファイルハッシュかつ同一プロファイル版の取込が既に存在 | 何も記録せず `E-IMP-001 AlreadyImported { importId }` と前回結果を表示 | FR-IMP-005, FR-IMP-008, AC-007 |
| 明細の重複（確実） | 指紋が既存観測情報と一致し、かつ残高列を持つ | `Duplicate`（主体 = System）として記録し件数に計上 | FR-IMP-005 |
| 明細の重複（不確実） | 指紋が一致するが残高列を持たない | `Unresolved` とし、重複候補として確認を求める | FR-MAT-003 |
| 事実の重複 | 複数の観測情報が同一の経済的事実を表す | 自動判定しない。候補提示 → 利用者が `Identified` で同一事実へ関連付け | FR-MAT-001, FR-IMP-005 |

取込は一つの Tx で行う。途中で失敗した場合は何も記録されないため、再実行で増殖しない（FR-IMP-008, NFR-REL-003）。

## 6.4.5. 候補の提示（同一性判定）

```haskell
candidates :: Id 'KObservation -> BookState -> [Candidate]
data Candidate = Candidate { target :: EntityRef, reasons :: [MatchReason] }
data MatchReason = AmountEqual | DateWithin Int | ReferenceEqual Text
                 | CounterpartySimilar [Text] | DescriptionSimilar [Text]
```

- 候補は経済的事実（未関連付け）と他の観測情報から探す。理由の一覧を必ず付ける（FR-MAT-002, UX-017）。
- 数値の総合点で並べ替えるが、総合点は表示しない。理由を表示する。
- 金額と日付が一致するだけでは確定しない。同一性判定は自動確定しない（FR-MAT-003, DEC-016）。

## 6.4.6. 不変条件・コマンド

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| I1 | 観測情報は削除・変更されない。変わるのは `resolution` のみで、その変更履歴はイベント列に残る。 | FR-IMP-002, FR-MAT-005 |
| I2 | `Identified` の対象は存在し、取消（Retracted）されていない経済的事実である。 | FR-TRC-006 |
| I3 | 取込結果の件数は `read = accepted + duplicates + needsReview + failed` を満たす。 | FR-IMP-006 |
| I4 | 失敗行は `errors` に必ず記録される。 | FR-IMP-007 |

コマンド：`DefineImportProfile`, `ImportStatement { evidence, profile, account, coverage?, rows :: [Either RowError [Text]] }`, `IdentifyObservation { obs, fact }`, `RejectCandidate`, `MarkDuplicate { reason }`, `IgnoreObservation { reason }`, `UnresolveObservation { reason }`。

`UnresolveObservation`（関連付けの訂正）は、関連先の事実に確定仕訳がある場合、影響確認（10.2）で関連する判断・仕訳を表示する。仕訳は変更しない（FR-MAT-005）。

未解決の観測情報は `CHK-OBS-01` / `CHK-OBS-02` として状態表示と締め準備に反映する（FR-MAT-006）。
