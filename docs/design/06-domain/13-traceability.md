# 6.13. Traceability（会計グラフ・由来・説明）

## 6.13.1. 関係の所有と向き

関係はグラフ専用のストアに保存しない。各集約が持つ参照から導出する（D3, 27.6）。向きは「派生側（後から生じた情報）→ 由来側（元になった情報）」に統一する。

| 関係 | from（派生側） | to（由来側） | 所有する集約・データ | 金額 | 適用時点 |
| --- | --- | --- | --- | --- | --- |
| EvidencedBy | 事実・判断・仕訳・照合 等 | 証憑 | EvidenceLink | — | — |
| ObservedFrom | 観測情報 | 取込（→ 取込元 CSV 証憑） | Observation | — | 取込 Tx |
| Identifies | 観測情報 | 経済的事実 | Observation.resolution | — | — |
| DerivedFrom | 仕訳 | 判断・事実・手動参照 | JournalEntry.origin | — | 会計日 |
| Recognizes | 判断（認識・非認識） | 経済的事実 | AccountingDecision | 判断金額 | effectiveOn |
| Measures | 判断（測定・見積り） | 経済的資源・事実 | AccountingDecision | 測定額 | effectiveOn |
| Settles | 事実（支払等） | 事実（購入等） | FactLink | 任意 | — |
| Allocates | 解消側明細 | 発生側明細 | Clearing.allocations | 充当額 | appliedOn |
| Clears | 消込 | 両明細 | Clearing | 合計 | appliedOn |
| ReconcilesWith | 観測情報 | 仕訳明細 | Reconciliation.pairs | 明細額 | 照合確定 Tx |
| Reverses | 反対仕訳 | 元仕訳 | JournalEntry.origin | — | 会計日 |
| Corrects | 訂正仕訳／事実の改訂／新消込 | 元の記録 | 各集約 | — | — |
| Supersedes | 新判断／新方針版／新証憑／再締め | 旧 | 各集約 | — | — |
| ContributesTo | 仕訳明細 | 報告の表示行 | Figure.contributions（計算時） | 寄与額 | 報告範囲 |

```haskell
data Edge = Edge
  { relation :: RelationKind, from, to :: EntityRef
  , amount :: Maybe Money, effectiveOn :: Maybe Day
  , recordedIn :: TxRef, endedIn :: Maybe TxRef }   -- 取消・取下げ・改訂で終了した Tx（FR-TRC-005）

edges :: BookState -> [Edge]                          -- 全関係の導出
```

## 6.13.2. 関係の妥当性

- 参照先の存在は decide で確認する。読込後は `CHK-INT-03` で再確認する（FR-TRC-006）。
- 循環の可否は関係ごとに定める（FR-TRC-007）：`Reverses`, `Corrects`, `Supersedes`, `DerivedFrom`, `Allocates`, `Settles` は自己参照と循環を禁止する（生成時に「既存の記録のみを参照できる」ことで構造上保証し、さらに検証する）。`RelatedTo`（FactLink）は対称関係であり循環の概念を持たない。

## 6.13.3. 探索

```haskell
data GraphQuery = GraphQuery
  { root :: EntityRef
  , direction :: Upstream | Downstream | Both      -- 由来方向／派生方向（FR-GRP-004）
  , depth :: Int, relations :: Maybe (Set RelationKind)
  , entityKinds :: Maybe (Set Kind), dateRange :: Maybe DateRange
  , limitPerNode :: Int, asOf :: AsOf }             -- FR-GRP-008, FR-GRP-010

explore :: GraphQuery -> BookState -> TraceTree

data TraceTree = Node EntityRef NodeSummary [(Edge, TraceTree)]
               | SeenAbove EntityRef                -- 既出ノードへの参照（FR-GRP-007）
               | Truncated Int                      -- 省略件数（FR-GRP-009）
```

- 会計グラフは一般に有向非巡回グラフ（DAG）であり木ではない。表示は木に展開し、二度目以降に現れるノードは `SeenAbove` として「↑ JE-… （上に表示）」と示す。同一の情報が別の情報に見えることを防ぐ（FR-GRP-007, AC-029）。
- 一つのノードからの関係が `limitPerNode` を超える場合は `Truncated n` として省略件数を示す。
- 過去時点（FR-GRP-010）：記録軸では指定 Tx までの前方部分を再生した状態で探索する。会計日軸では `effectiveOn` が指定日より後の関係を除く。現在の消込・訂正関係を過去に存在したかのように表示しない。
- 会計グラフは Tx 履歴（`owl log`）とは別の照会であり、Tx の前後関係を会計上の関係として表示しない（FR-GRP-011）。

## 6.13.4. 由来の状態（FR-TRC-025）

```haskell
provenance :: EntityRef -> BookState -> Provenance
data Provenance = Provenance { path :: [EntityRef], gaps :: [Gap] }
data Gap = NoDecision              -- 判断のない仕訳（手動仕訳で参照もない）
         | NoFact                  -- 事実のない判断
         | EvidenceMissing         -- 証憑未登録（未調査）
         | EvidenceUnobtainable    -- 調査の結果存在しない（宣言済み）
         | EvidenceFileMissing | EvidenceFileAltered | EvidenceNotChecked
```

由来の経路は「表示行 → 明細 → 仕訳 → 判断 → 事実 → 観測情報・証憑」を標準とし、経路が途切れる箇所を `Gap` として明示する（AC-030）。

## 6.13.5. 説明（explain）

```haskell
explainBalance  :: Id 'KAccount -> AsOf -> BookState -> Explanation
explainDecision :: Id 'KDecision -> BookState -> Explanation
explainFigure   :: FigureRef -> ReportSpec -> BookState -> Explanation
explainItem     :: LineRef -> AsOf -> BookState -> Explanation   -- 未消込明細：当初・充当・残額
```

`explainBalance` は寄与明細を由来（判断・処理区分）ごとにまとめ、各まとまりについて事実・判断・証憑・方針・計算（`Calculation`）を示し、最後に合計の計算式を示す（17.5）。
