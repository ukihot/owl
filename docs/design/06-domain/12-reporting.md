# 6.12. Reporting（財務報告）

## 6.12.1. 計算

すべて純粋関数とする。

```haskell
data ReportSpec = ReportSpec
  { kind :: TrialBalance | BalanceSheet | IncomeStatement
  , range :: AsOfDay Day | During DateRange
  , basis :: PostedOnly | IncludingDrafts          -- 確定情報と試算の区別（FR-RPT-012）
  , at :: TxRef                                    -- 記録軸（6.14.3）
  , specVersion :: Int }                           -- 計算仕様の版（FR-RPT-017）

data Statement = Statement { header :: ReportHeader, figures :: [Figure] }
data Figure = Figure
  { figureRef :: FigureRef                         -- 報告種別＋表示行キー。追跡の起点（FR-TRC-020）
  , label :: Text, amount :: Money, children :: [Figure]
  , contributions :: [(LineRef, Money)] }          -- 寄与した明細と寄与額（FR-TRC-021）

data ReportHeader = ReportHeader
  { range, currency, status :: Final | Provisional | IncludesDrafts
  , ledger :: Text                                 -- 初期は "primary" のみ（4.2）
  , policies :: [PolicyRef], generatedAt :: TxRef
  , limitations :: [Limitation] }                  -- 例：IFRS 準拠主張なし、CF 計算書未対応、税務未対応

report :: ReportSpec -> BookState -> Statement
```

| 報告 | 定義 | 要件 |
| --- | --- | --- |
| 仕訳帳 | 確定仕訳を会計日・転記順で列挙 | FR-RPT-001 |
| 総勘定元帳 | `ledgerOf` | FR-RPT-002 |
| 試算表 | 科目ごとの借方合計・貸方合計・残高 | FR-RPT-003 |
| 貸借対照表 | 指定日時点の資産・負債・純資産。純資産に「当期純損益」と「繰越利益（導出）」を含む | FR-RPT-004 |
| 損益計算書 | 指定期間の収益・費用・損益 | FR-RPT-005 |
| キャッシュ・フロー計算書 | P1。未対応であることを `limitations` に示す | FR-RPT-006 |
| 資本変動 | P1。同上 | FR-RPT-007 |
| 補足情報 | 適用方針、対象期間の重要な判断・見積り・手動判断の一覧 | FR-RPT-008 |

## 6.12.2. 表示区分と繰越利益

- 表示区分は勘定科目の木（6.1.2, 付録A）で決まる。財務諸表の各行は集計科目であり、その下に転記科目が並ぶ。貸借対照表は要素「資産・負債・純資産」の部分木を、損益計算書は要素「収益・費用」の部分木を、それぞれ木の順に集計する。
- 流動・非流動等の区分は、IAS 1 を参照した集計科目として標準科目体系に含める。利用者は集計科目の追加や親の付替えで表示を調整できる。
- 損益科目の残高は会計年度の範囲で集計する。前年度までの損益の累計は、貸借対照表の純資産に「繰越利益（導出）」として表示する。決算振替仕訳は生成しない（6.2）。
- これにより、任意の状態で `資産 = 負債 + 純資産`（導出行を含む）が成立する（P-09）。

拠点別・部門別・分析軸別の集計は P1 とする。拠点・部門・分析軸は仕訳明細の `LineTags`（6.24.1）に持ち、指定した報告はその値を割り当てた明細だけを集計する。割り当てのない明細は `Unassigned` として別に示し、全ての値と `Unassigned` の合計は帳簿全体の報告と一致させる（MG1）。拠点別集計の条件と対象 ID を報告の根拠に含める（FR-MST-001）。

## 6.12.3. 確定報告（FinalizedReport）

```haskell
data FinalizedReport = FinalizedReport
  { reportId :: Id 'KReport, spec :: ReportSpec      -- spec.at = 基準 Tx
  , figures :: [Figure]                              -- 当時の計算結果をそのまま保存
  , notes :: [Note], title :: Text
  , lineage :: ReportLineage                         -- 元の報告との関係（6.17.7）
  , approval :: Maybe Day, issuances :: [Issuance]   -- 承認・交付（6.17.7）
  , digest :: Sha256 }                               -- 正規化した数値・注記・表題・系譜のハッシュ
```

- `owl report … --finalize` または締め処理で作成する（FR-RPT-016）。
- 再現確認（FR-RPT-017）：基準 Tx まで再生し、同じ仕様で再計算した結果のハッシュを `digest` と比較する。一致すれば「再現済み」、計算仕様の版が異なり結果が変わった場合は「計算仕様の変更により相違」と表示する。保存した `figures` は常に表示できる。
- 同一の仕様・基準 Tx・系譜の確定報告は一つ（再実行は既存を返す。RV7）。
- 承認・交付、差し替え、修正再表示・遡及適用・組替えは 6.17.7・6.17.8 に定める。

## 6.12.4. 比較と由来

- 比較表示（FR-RPT-014）：二つの `ReportSpec`（異なる期間）の結果を行キーで並べる。
- 由来（FR-RPT-015）：各 `Figure` の `contributions` を起点に会計グラフを探索する（6.13）。
