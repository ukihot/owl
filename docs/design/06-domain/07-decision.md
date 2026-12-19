# 6.7. Decision（会計判断）

## 6.7.1. AccountingDecision 集約

```haskell
data AccountingDecision = AccountingDecision
  { decisionId :: Id 'KDecision
  , subjects :: NonEmpty EntityRef            -- 主に経済的事実。複数可（FR-DEC-002）
  , basedOn :: Map (Id 'KFact) Int            -- 判断時点の各事実の版番号
  , kind :: DecisionKind
  , treatment :: Treatment
  , outcome :: Outcome
  , basis :: Basis
  , actor :: Actor
  , decidedOn :: Day                          -- 判断日
  , effectiveOn :: Day                        -- 判断の適用時点（会計日）
  , manual :: Bool                            -- 方針外の処理（FR-POL-006）
  , change :: Maybe ChangeCategory            -- 会計上の変更区分（6.17.3。改訂・訂正では必須、C1・C2）
  , periodEffects :: [PeriodEffect]          -- 遡及処理の期間別影響額（6.17.8、RS1〜RS3）
  , impracticable :: Maybe (FiscalYearId, Reason)
  , status :: Proposed | Confirmed | Superseded (Id 'KDecision) | Withdrawn Reason }

data DecisionKind = Recognition | NonRecognition | Measurement | Classification
                  | Estimate | Settlement

data Treatment                                  -- 処理区分。方針の supported と照合する
  = Expense | CapitalizePPE | RecognizePayable | RecognizeReceivable | RecognizeRevenue
  | SettleOpenItem | TransferFunds | OwnerEquity | Borrow | Repay
  | NoEntry | Depreciate | OtherTreatment Text

data Outcome
  = Postings (NonEmpty ProposedLine) (Maybe Amends)   -- 生成すべき仕訳明細と、訂正の方式（6.17.6）
  | NoPosting { revisitWhen :: Maybe Text }     -- 認識しない（FR-DEC-004）

data Basis = Basis
  { reason :: Reason                            -- 定型処理では既定理由（後述）
  , inputs :: [(Text, Text)]                    -- 判断に使用した情報
  , policy :: Maybe PolicyRef                   -- 適用した方針と版
  , estimates :: [Estimate]                     -- 名称、値、単位、前提条件、適用時点
  , calculation :: Maybe Calculation }          -- 測定の算定根拠（FR-DEC-005, FR-TRC-014）

data Amends = AmendsByCorrection (Id 'KJournal) | AmendsByAdjustment (Id 'KJournal)   -- 対象はグループの根（K1）

data Calculation = Calculation
  { method :: Text, inputs :: [(Text, Rational)]
  , steps :: [Text], result :: Money, rounding :: Maybe RoundingTrace }
```

## 6.7.2. 不変条件

| ID | 不変条件 | 要件 |
| --- | --- | --- |
| D1 | 確定した判断は変更できない。変更は理由付きの新しい判断による `Supersede` で行い、旧判断は `Superseded` になる。 | FR-DEC-009, 3.5 |
| D2 | 改訂の連鎖は循環せず、一つの判断の後継は高々一つ。 | FR-TRC-007 |
| D3 | `Postings` の明細は確定時に仕訳と同じ検証（貸借一致・通貨・科目）を満たす。 | FR-JNL-003 |
| D4 | `policy` は `effectiveOn` に適用される版でなければならない（自動設定する）。 | FR-DEC-001, FR-POL-004 |
| D5 | `treatment` が適用版の `supported` に含まれない場合、`manual = True` と理由の明示がなければ確定できない。 | FR-POL-006 |
| D6 | 対象は存在し、取消されていない。 | FR-TRC-006 |
| D7 | 提案（Proposed）と確定（Confirmed）を区別する。仕訳の生成元にできるのは確定判断のみ。 | FR-DEC-007, AC-010 |
| D8 | `NonRecognition` は理由を必須とする。 | FR-DEC-004 |
| D9 | 規則による自動確定（P1）では `actor = Rule ruleRef` を記録する。 | FR-DEC-008, UX-017 |

**定型処理の既定理由**（UX-018）：処理区分が適用方針の `supported` に含まれ、`NonRecognition`・手動判断・改訂のいずれでもない場合に限り、理由の入力を省略できる。このとき理由は `"Routine treatment under <policy>@<version>: <treatment>"` として記録され、表示上も既定理由であることが分かる。

**処理区分の推定**：明細から処理区分を推定する純粋関数 `inferTreatment :: NonEmpty ProposedLine -> Account.State -> Treatment` を用意する（例：借方が費用科目なら `Expense`、借方が非流動資産なら `CapitalizePPE`）。推定結果は確定前に表示し、利用者が上書きできる（UX-017）。

## 6.7.3. コマンドとイベント

| コマンド | 生成するイベント | 備考 |
| --- | --- | --- |
| `ProposeDecision` | `DecisionProposed` | 提案（P1 の自動提案もこの形で記録） |
| `ConfirmDecision` | `DecisionConfirmed` ＋（`Postings` の場合）`JournalDrafted` | 仕訳下書きを同じ Tx で生成。`--post` 指定時は `JournalPosted` も |
| `RecordDecision` | `DecisionProposed` ＋ `DecisionConfirmed` ＋ … | 提案と確定を一度に |
| `WithdrawProposal` | `DecisionProposalWithdrawn` | 提案の取下げ |
| `SupersedeDecision` | `DecisionProposed`, `DecisionConfirmed`, `DecisionSuperseded` | 旧判断は残る |

仕訳の生成元の関係（FR-JNL-010）：一つの判断から複数の仕訳（例：取得時と後日の振替）を、複数の判断から一つの仕訳を生成できる。仕訳側が `NonEmpty (Id 'KDecision)` を持つ。

## 6.7.4. 照会

```haskell
decisionHistory :: Id 'KDecision -> BookState -> [AccountingDecision]  -- 改訂の連鎖（FR-DEC-011）
staleDecisions  :: BookState -> [(Id 'KDecision, StaleReason)]
  -- 対象事実の改訂（basedOn < 現行版）、対象事実の取消、参照する誤謬の評価の改訂（6.17.4）等（FR-EVT-008）
supersedeImpact :: Id 'KDecision -> BookState -> Impact                 -- FR-DEC-010（10.2）
explainDecision :: Id 'KDecision -> BookState -> Explanation            -- FR-TRC-013
```

`explainDecision` は FR-TRC-013 の 7 つの問い（何を・なぜ・何を根拠に・どの方針で・どの見積りで・誰が・後から変更されたか）にそれぞれ対応する項目を返す。

## 6.7.5. 判断規則（DEC-016、P1）

DEC-016（FR-DEC-013）により、会計判断を記録・検証・説明できることは P0、会計判断そのものの自動化は P1 とする。組込みの決定論的な計算（定額法の償却、6.15.2）は P0 であり、本節の判断規則とは別物である。組込み計算による判断の主体は `System`（計算の種類と OWL の計算仕様の版）とし、`Calculation` で計算条件・方法・方針を残す。

以下は P1 の利用者定義の判断規則である。汎用的なルールエンジン（任意の式・スクリプトの評価）は作らず、条件と雛形の宣言だけを扱う（P3 の除外対象）。

```haskell
data DecisionRule = DecisionRule
  { ruleId :: Text, ruleVersion :: Int
  , when :: RuleCondition        -- 事実の種類、取引先、摘要の部分一致、金額範囲、観測元口座
  , propose :: RuleOutcome        -- 処理区分と明細の雛形（金額は事実の金額から決まる）
  , autoConfirm :: Bool }         -- 利用者が明示的に有効化した場合のみ True

applyRules :: PolicyVersion -> BusinessEvent -> [ProposedDecision]   -- 純粋・決定論的
```

- 規則は会計方針の版の一部であり、規則の追加・変更は方針の新しい版になる（PO4）。どの判断がどの規則の何版で作られたかを `actor = Rule` で記録する（FR-DEC-008, UX-017）。
- 同じ入力に複数の規則が当てはまる場合は提案を作らず、利用者に選ばせる（決定論と説明可能性のため）。
- `autoConfirm` の規則による判断は確定まで行う（定型処理）。転記は行わず、利用者の `owl post` を待つ。ただし Phase 14 の実装では「自動提案は確定せず、利用者確認なしに確定しない」指示を優先し、`autoConfirm` は印として記録するだけで確定しない。この緊張は yu レビュー待ち。
- 規則は処理区分が方針の `supported` に含まれる場合に限る（手動判断を自動化しない）。
- 同一性判定と消込には規則による自動確定を適用しない（FR-MAT-003, FR-CLR-008）。

## 6.7.6. テスト観点

- 確定判断の内容変更コマンドが存在しないこと、改訂で旧判断が残ること（D1, UC-008）。
- 方針外の処理区分が `manual` なしで拒否されること（D5）。
- 事実の改訂後、旧版に基づく判断が `staleDecisions` に現れること（F3）。
- 判断の改訂が確定仕訳を自動で取り消さないこと（FR-DEC-010）。
