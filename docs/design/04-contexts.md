# 4. 境界づけられたコンテキスト

## 4.1. コンテキスト一覧

要件定義書 27.3 の責務候補を、以下のコンテキストとして確定する。

| コンテキスト | 責務 | 集約 | 主な要件 | 初期 |
| --- | --- | --- | --- | --- |
| Shared Kernel | 金額、識別子、日付、主体、参照、検証結果 | （値オブジェクトのみ） | DR-*, FR-TRC-001 | P0 |
| Book | 帳簿、勘定科目と補助科目 | Book, Account（Subaccount は子） | FR-BOOK-*, FR-ACC-*, FR-MST-002〜003 | P0 |
| Master | 拠点、取引先、仕訳辞書 | Office, Counterparty, JournalTemplate | FR-MST-001, FR-MST-004〜006 | P0（JournalTemplate は P1） |
| Management | 分析軸、部門と部門階層、定期取引、逆仕訳の予定、予算、費用配賦、資金繰り予測、仮想帳簿（6.24） | Dimension, Department, DepartmentHierarchy, RecurringTransaction, Budget, AllocationRule | FR-MGT-001〜014 | P1（予算・費用配賦・高度な予測モデルは P2） |
| Period | 会計年度、会計期間 | FiscalYear | FR-PRD-* | P0 |
| Evidence | 証憑（業務上の書類と原本）、関連付け、Waiver | Evidence, EvidenceLink, EvidenceWaiver | FR-EVD-* | P0 |
| Ingestion & Matching | 取込プロファイル、取込、観測情報、同一性判定 | ImportProfile, ImportBatch, Observation | FR-IMP-*, FR-MAT-* | P0 |
| Fact | 経済的事実と事実間の関係 | BusinessEvent, FactLink | FR-EVT-* | P0 |
| Policy | 会計方針とその版、判断規則 | AccountingPolicy | FR-POL-* | P0（判断規則は P1） |
| Decision | 会計判断 | AccountingDecision | FR-DEC-* | P0 |
| Ledger | 仕訳、転記、取消・訂正・差額修正、元帳照会 | JournalEntry | FR-JNL-*, FR-LDG-*, FR-COR-* | P0 |
| Clearing | 債権債務（未消込明細）、消込 | Clearing（OpenItem は導出） | FR-OPN-*, FR-CLR-* | P0 |
| Reconciliation | 外部明細との照合 | Reconciliation | FR-REC-* | P0 |
| Closing | 締め、再開、締め準備評価 | PeriodClose | FR-CLS-* | P0 |
| Reporting | 財務諸表の計算、確定報告、報告版の承認・交付 | FinalizedReport | FR-RPT-* | P0（修正再表示等は P1） |
| Change | 会計上の変更区分、評価判断（誤謬・重要性）、期間別影響額 | Assessment | FR-CHG-*, FR-COR-011〜013 | P0 |
| Traceability | 会計グラフ、由来、説明 | （導出のみ） | FR-TRC-*, FR-GRP-* | P0 |
| History | 参照の解決（Tx・締め・報告版・ラベル・日時）、意味的差分、時点照会、変更履歴 | （導出のみ） | FR-DIF-*, FR-HIS-*, FR-VER-* | P0 |
| Asset Subledger | 経済的資源、会計上の評価、定額法償却、処分 | EconomicResource, AssetValuation | FR-AST-* | P0（FR-AST-004 は P2） |
| Taxpayer | 納税者、課税期間ごとの属性、消費税の計算方式の履歴 | Taxpayer | FR-TXP-* | P0 |
| LegalRule | 法令の規則（版・出典・確認状態）と規則の選択 | （不変のデータ。採用は Book のイベント） | FR-RUL-* | P0 |
| Preservation（Compliance） | 保存義務、保存措置、法定保存の評価、保存期間、税務調査向けの出力 | PreservationObligation, PreservationRecord, ComplianceAssessment | FR-PRS-*, FR-ETX-*, FR-RET-*, FR-INS-* | P0（スキャナ保存・完全な出力は P1） |
| Tax | 税務上の判断（課税区分・税率・計算方式の適用）と仕入税額控除 | TaxAssessment | FR-TAX-* | P0（001〜004, 008, 014）、P1（010〜013）、P2（005〜007） |
| Storage | 保存先、原本の所在、原本の検証 | StorageProvider, StorageLocation | FR-STG-* | P0（ローカル）、P1（NAS・S3・端末） |
| Membership | 組織、端末、権限、失効、Epoch | Membership | FR-MEM-* | P0 |
| Actor | 利用者、パスキー、本人確認を求める方針、承認の検証 | ActorRegistry | FR-ACT-* | P1 |
| Sync（Infrastructure） | Quarantine、昇格、統合の実行、同期の状態 | （ドメインの集約を持たない。統合の判断は `mergeBranches`） | FR-SYN-*, FR-DST-* | P0 |
| Crypto（Infrastructure） | 暗号化・署名・鍵の保管と配布 | （ドメインの集約を持たない。鍵の版は Membership のイベント） | DR-050〜053, NFR-SEC-* | P0 |

Domain のコンテキストは、すべて owl（Haskell）の単一プロセス内のモジュール名前空間として実装する（27.4：論理分離と物理分離の区別）。hushway（Rust）はコンテキストを持たない（3.1）。Storage（保存先）と Network（通信）は混同しない：Storage は Domain のコンテキスト、Network は Infrastructure と Rust のプロセスの責務である。

## 4.2. コンテキストマップ

```
           Evidence ◄─────────────── 証憑の関連付け（全コンテキストから）
              ▲
              │ ObservedFrom（取込元 CSV）
 Ingestion & Matching ──Identifies──► Fact ◄──FactLink（Settles 等）
                                       ▲
                    Policy ──適用版──► Decision ──Recognizes/Measures──┘
                                       │
                                       ▼ DerivedFrom
 Period ──転記可否──────────────────► Ledger ◄──── Opening（期首残高）
   ▲                                   │ 確定仕訳明細
   │                     ┌─────────────┼──────────────┐
   │                     ▼             ▼              ▼
   │                 Clearing   Reconciliation    Reporting
   │                     │             │              │
   └───── Closing ◄──────┴─────────────┴──────────────┘
              （全コンテキストを読み、締め記録を書く）

 Master ──Counterparty ID──► Fact・Evidence・Ledger
   │                            │
   └──Office──► 申告関連資料  └──Subaccount ID──► Book/Account

 Change：Decision・Ledger・Reporting の訂正と報告版に、変更区分と評価判断を与える（6.17）
 Traceability / History：全コンテキストの状態とイベント列を読み取るのみ

 LegalRule ──規則──► Taxpayer ──課税期間の属性──► Tax ──読取──► Fact・Decision・Ledger
     │                   │                              （Ledger へは書き込まない）
     └──規則──► Preservation ◄──証憑・所在・検証── Evidence ◄──所在── Storage
                    （保存義務・措置・評価。Ledger へは書き込まない）

 Membership：Tx の署名者と Epoch の正当性を与える（全コンテキストの記録の受入れの前提）
 Actor：Tx の主体と承認の正当性を与える。Epoch は Membership と共有する（6.25）
```

上流・下流の規則：

- 矢印の向きに参照が流れる。下流コンテキストの集約は上流の識別子を保持してよいが、上流は下流を参照しない（例：仕訳は会計判断を参照する。会計判断は仕訳を参照しない）。
- 逆方向の追跡（FR-TRC-004）は保存された逆参照ではなく、Traceability の導出グラフで実現する。

## 4.3. 中核パターン（decide / apply）

すべてのコンテキストは同じ形を取る。

```haskell
-- 実行文脈：時計・主体・識別子供給を外から渡すことで decide を純粋に保つ
data Context = Context
  { ctxNow   :: UTCTime        -- 記録日時（Tx に入る。順序の根拠ではない）
  , ctxActor :: Actor          -- 利用者
  , ctxPeer  :: PeerId         -- 記録した端末（Actor とは別の概念）
  , ctxEpoch :: Epoch          -- 記録した時点の Membership Epoch
  , ctxIds   :: IdSupply       -- 無限の乱数接尾辞列。テストでは固定列を渡す
  , ctxRules :: RuleSet        -- 採用済みの法令の規則（6.19）
  }

data Accepted = Accepted
  { events  :: [DomainEvent]   -- 空でない
  , notices :: [Notice]        -- 受理したが利用者に伝えるべき事項（例：取引先不一致）
  }

decide :: Context -> Command -> BookState -> Either DomainError Accepted
apply  :: TxHeader -> BookState -> DomainEvent -> BookState    -- 全域関数。検証しない
replay :: [Tx] -> BookState                                   -- foldl' による再生
```

規則：

1. **検証は decide でのみ行う。** apply は「既に起きた事実」を状態に反映するだけであり、失敗しない。
2. **一つのコマンドは一つの Tx になる。** decide が返したイベント列は一つの Tx として原子的に保存される（8 章、9.5）。
3. **decide は他コンテキストの状態を読み取り専用で参照できる。** ただし 4.2 の上流方向に限る。
4. **apply は Tx ヘッダ（Tx ID・記録日時・主体・端末）を各エンティティの生成・変更記録に刻む。** これが時間的追跡（FR-TRC-010）と記録上の時点（FR-HIS-011）の根拠になる。
5. **受信したデータと外部で変更されたデータは decide を経ていない。** そのため Quarantine（9.11.6）と読込後の第 7 章の帳簿全体の検証で不変条件を再確認する（FR-VER-006, FR-SYN-005）。

```haskell
data BookState = BookState
  { book :: Book.State, accounts :: Account.State, periods :: Period.State
  , evidence :: Evidence.State, ingestion :: Ingestion.State, facts :: Fact.State
  , policies :: Policy.State, decisions :: Decision.State, ledger :: Ledger.State
  , clearings :: Clearing.State, reconciliations :: Reconciliation.State
  , closes :: Close.State, reports :: Report.State, assets :: Asset.State
  , assessments :: Change.State, taxpayers :: Taxpayer.State, rules :: RuleSetState
  , masters :: Master.State
  , preservation :: Preservation.State, tax :: Tax.State, storage :: Storage.State
  , membership :: Membership.State
  , txLog :: Seq TxHeader }
```

`accounts` は勘定科目と補助科目を保持する。Master は拠点・取引先・仕訳辞書を保持し、Book/Account と同じ帳簿イベント列から再生される。参照先の表示名や残高を他のコンテキストに複写しない。

## 4.4. CQRS：説明可能性のための読み取りモデル

イベントソーシング（4.3）は、確定した記録を失わないための**記録の手段**である。記録が残っているだけでは、利用者は「この数字はどこから来たのか」に答えられない。OWL の説明可能性（3.1 Traceability First、FR-TRC-*）は、書き込みと読み取りを分け、**読み取り側を利用者の問いに答える形で設計する**ことで実現する。

```
             Command                                   Query
 ┌───────────────────────────────┐        ┌──────────────────────────────────────┐
 │ 集約・decide・ドメインサービス │        │ 読み取りモデル（射影）                 │
 │ 不変条件を守る                 │ events │ 利用者の問いに、根拠付きで答える       │
 │ Either [Error] [Event]        ├───────►│ View / Explanation                    │
 │ 検証に必要な最小限の状態だけ   │        │ 会計日軸・記録軸の時点指定             │
 └───────────────────────────────┘        └──────────────────────────────────────┘
        Domain.<コンテキスト>                     Query.<読み取りモデル>
```

| 観点 | 書き込み側（Command） | 読み取り側（Query） |
| --- | --- | --- |
| 責務 | 不変条件の維持、イベントの決定 | 問いへの回答と、その根拠の提示 |
| 入力 | コマンドと、検証に必要な最小限の状態 | イベント列（全体または時点までの前方部分） |
| 出力 | `Either [Error] [Event]` | 答え ＋ 根拠（構成要素、由来、規則、計算、訂正の経緯、記録 Tx） |
| 依存 | 読み取りモデルに依存しない | 書き込み側のイベントにだけ依存する |
| 形 | 集約ごと | 問いごと（同じイベントから複数のモデルを作ってよい） |

規則：

1. **集約に問い合わせ用の機能を持たせない。** 一覧・集計・説明は読み取りモデルの責務である。集約が持つのは、自分の不変条件と状態遷移に必要な振る舞いだけ（4.1 のモデル貧血の防止と矛盾しない）。
2. **書き込み側の検証に読み取りモデルを使わない。** 過剰消込の防止に必要な「明細の当初金額と有効な充当額の合計」のように、検証に必要な値は書き込み側が自分の状態から求める。読み取りモデルの都合で不変条件が変わらないようにする。
3. **読み取りモデルの答えには必ず根拠を付ける。** 金額なら寄与した明細と寄与額、状態なら判定に使った記録、関係なら関係の種類・金額・適用日・記録 Tx・取消や訂正の理由。根拠を辿れない部分は「不足」として明示する（FR-TRC-025）。
4. **時点を指定できるようにする。** 会計日軸（`--as-of`）と記録軸（`--at`）の両方で問えるようにし、後から記録された関係を過去にもあったかのように見せない（FR-GRP-010, FR-HIS-012）。
5. **読み取りモデルは使い捨ててよい。** 正本はイベント列であり、読み取りモデルはいつでも再構築できる（9.13 の派生データと同じ扱い）。
6. **過去の検証の成功を現在の状態として見せない。** 所在・検証・評価は確認した時刻を必ず示す（FR-STG-003）。
7. **法令に基づく判定には、規則の版と出典を必ず添える。** 専門家の確認を前提にせず、それを条件とする操作を作らない（6.19.3）。

主な読み取りモデル：

| 読み取りモデル | 答える問い | 根拠として返すもの | 要件 |
| --- | --- | --- | --- |
| `OpenItemView` | この債権債務はいくら残っているか。何によって決済されたか | 当初金額、有効な充当（消込・金額・適用日・解消側明細）、取消・訂正された充当とその理由、発生原因（仕訳→判断→事実→証憑） | FR-OPN-*, FR-CLR-011, UC-004〜007 |
| `BalanceExplanation` | なぜこの残高か | 寄与明細と寄与額、由来ごとのまとまり、計算式 | FR-LDG-003, FR-TRC-021, 17.5 |
| `StatementView` | 財務諸表の各行はどう集計されたか | 表示行ごとの寄与明細、集計条件、適用方針 | FR-RPT-*, FR-TRC-020〜022 |
| `TraceGraph` | この情報は何から生まれ、何に影響したか | 意味のある関係（6.13.1）と経路、既出ノード・省略の明示 | FR-TRC-*, FR-GRP-* |
| `DecisionExplanation` | なぜこの会計処理をしたか | FR-TRC-013 の 7 つの問いへの回答 | FR-DEC-*, FR-TRC-013 |
| `ChangeLog` / `SemanticDiff` | 何が・いつ・誰によって・なぜ変わったか | Tx、主体、理由、財務への影響 | FR-HIS-*, FR-DIF-* |
| `StatusView` | 何が未処理で、締めるには何が必要か | 検証項目ごとの結果と対象（第 7 章） | UX-004, FR-CLS-* |
| `ReportVersionView` | どの報告版を誰に交付し、何が修正されたか | 承認・交付・修正の経緯、期間別影響額（6.17.7〜6.17.8） | FR-RPT-019〜027 |
| `ComplianceView` | この証憑は保存義務を満たしているか | 保存義務・実施した措置・所在と最終確認日時・満たした／満たしていない要件・規則の版と確認状態 | FR-PRS-*, FR-ETX-* |
| `RetentionView` | いつまで保存する必要があるか | 起算日・期限・根拠の規則・複数の義務のうち最長のもの | FR-RET-* |
| `EvidenceSearchView` | 取引年月日・金額・取引先で探す | 確認済みの記載事項、索引の鮮度 | FR-ETX-003, NFR-PRF-008 |
| `LocationView` | 原本はどこにあり、いつ確認したか | 所在ごとの状態と確認時刻、保管者、検証の記録 | FR-STG-* |
| `TaxpayerView` | この課税期間の納税者の属性と計算方式は何か | 課税期間の属性・計算方式・適用可否の評価と規則 | FR-TXP-* |
| `OfficeView` / `AccountMasterView` | 拠点と、会計要素別に並べた科目・補助科目は何か | 識別子・現在値・変更履歴。科目は表示区分・コード順 | FR-MST-001〜003 |
| `CounterpartyView` | この取引先の属性と関連記録は何か | 取引先 ID・属性・変更履歴、関連する仕訳・未消込明細・証憑 | FR-MST-004 |
| `JournalTemplateView` | どの仕訳辞書を入力欄に展開できるか | 辞書 ID・明細の型・状態 | FR-MST-005（P1） |
| `InspectionExport` | 税務調査向けの一覧 | 一覧の行と原本の対応、ハッシュの照合結果 | FR-INS-* |
| `SyncView` | 他の端末と同期できているか | 端末ごとの接続状態・最終同期日時・未同期・隔離中・競合 | FR-SYN-009, FR-DST-008 |

命名：読み取りモデルは `*View`、説明を返すものは `*Explanation` とする（CLAUDE.md の命名規則に追加）。
