# 10. アプリケーション層

## 10.1. ユースケース

| ユースケース | CLI | 処理 | 要件 |
| --- | --- | --- | --- |
| 帳簿の作成 | `owl init` | `CreateBook` ＋ `CreateOrganization`（最初の端末を Owner）＋鍵の生成・復旧コードの表示（9.8.5）＋既定の保存先の登録 | UC-001, FR-BOOK-001, UX-003 |
| マスタ管理 | `owl master office / counterparty` | 拠点・取引先の登録、変更、状態管理。初回拠点は `CreateBook` と同じ Tx で登録 | FR-MST-001, FR-MST-004 |
| 科目マスタ | `owl account subaccount` | Account 集約経由で補助科目と指定必須設定を管理。残高は Ledger から導出 | FR-MST-002〜003 |
| 証憑の取引先 | `owl evidence add / counterparty` | 取引先 ID を割り当てる。書類に記載された相手方の抽出値は別に保持 | FR-MST-004 |
| 仕訳辞書（P1） | `owl master template` | 辞書の登録・選択・編集可能な下書きへの展開。確定は `owl post` の明示操作 | FR-MST-005 |
| 拠点・部門・分析軸別の報告（P1） | `owl report --office <OFF> --dept <DPT> --dim <DIM>=<値>` | 明細の分類で集計し、未割当は `Unassigned` として全体との差を説明（MG1） | FR-MST-001, FR-MGT-001, FR-MGT-002 |
| 分析軸・部門（P1） | `owl dim` / `owl dept` | `RegisterDimension`・`SetAxisRequirement`・`ReassignLineTags`・`RegisterDepartment`・`AdoptHierarchyVersion` | FR-MGT-001, FR-MGT-002 |
| 定期取引・逆仕訳（P1） | `owl recur` / `owl reversal` | 発生回・取崩しの下書きを作る。確定は `owl post` の明示操作 | FR-MGT-003, FR-MGT-004 |
| 予算・配賦（P2） | `owl budget` / `owl alloc` | 予算の版と予実差異、配賦の下書き | FR-MGT-005, FR-MGT-006 |
| 資金繰り予測（P1） | `owl forecast` | `ForecastSpec` から `CashFlowForecastView`。帳簿に記録しない | FR-MGT-007, FR-MGT-009〜014 |
| 仮想帳簿（P1） | `owl sandbox` | `.owl/sandbox/<id>/` に正本を写して操作し、正本との差分を示す | FR-MGT-008 |
| 納税者の登録 | `owl taxpayer register / profile / method` | `RegisterTaxpayer`・`RecordPeriodProfile`・`SelectConsumptionTaxMethod` | FR-TXP-* |
| 期首残高 | `owl opening` | 期首残高仕訳の作成・転記、証憑関連付け | FR-BOOK-004 |
| 証憑の取得 | `owl evidence add` | 原本の保存（9.12.2）→ `AcquireEvidence`・`LocationRegistered`・`EvidenceVerified`・保存区分の判定（一つの Tx） | FR-EVD-*, FR-STG-* |
| 銀行明細の取込 | `owl import` | 証憑の取得 ＋ `ImportStatement`（一つの Tx） | UC-002, FR-IMP-* |
| 同一性の確認 | `owl match` | 候補照会、`IdentifyObservation` 等 | FR-MAT-* |
| 事実の記録 | `owl add` | `RecordFact` | FR-EVT-* |
| 会計判断 | `owl decide` / `owl review` | `RecordDecision` / `ConfirmDecision` | FR-DEC-* |
| 転記 | `owl post` | `Post` | FR-JNL-* |
| 単純な取引の一括操作 | `owl add … --entry … --post` | `RecordFact` ＋ `RecordDecision` ＋ `Post` を一つの Tx で。3 つの記録は別々に残る | 7.1, UX-018 |
| 機材の購入と未払金 | 証憑登録 → `owl add purchase` → `owl decide` → `owl post` | 上記の組合せ | UC-003 |
| 部分決済・全額決済 | 取込 → `owl match` → `owl decide`（Settlement）→ `owl post` → `owl clear` | | UC-004, UC-005 |
| 一括決済 | `owl clear <支払明細> --to A=… --to B=… --to C=…` | `Clear` | UC-006 |
| 消込の訂正 | `owl amend CLR-…` | `CorrectClearing` | UC-007 |
| 会計判断の訂正 | `owl amend DEC-…` | `SupersedeDecision`（変更区分・評価判断を添える）＋ `Correct` または `Adjust`（同一 Tx、影響確認必須） | UC-008, FR-CHG-* |
| 仕訳の訂正 | `owl reverse` / `owl amend JE-… --method correct|adjust` | 6.17.6 の取消・訂正・差額修正 | FR-COR-001〜013 |
| 誤謬・重要性の評価 | `owl assess` | `RecordAssessment`（6.17.4） | FR-CHG-002〜004 |
| 報告版の承認・交付・修正 | `owl report approve / issue / restate / retro / reclassify` | 6.17.7〜6.17.8 | FR-RPT-019〜027 |
| 財務諸表から証憑まで | `owl report bs` → `owl explain`/`owl trace`/`owl graph` | 照会 | UC-009 |
| 銀行残高照合 | `owl reconcile` | Reconciliation 一式 | UC-010 |
| 月次締め | `owl status` → `owl close 2027-01 --dry-run` → `owl close 2027-01 --ack …` | `ClosePeriod` | UC-011 |
| 過去の財務情報の比較 | `owl diff close/2027-01 --period 2027-01` | 照会 | UC-012 |
| 過去時点の帳簿 | `owl report bs --as-of … --at close/…` | 照会 | UC-013 |
| 固定資産 | `owl asset register / establish / depreciate / revise / dispose` | 6.15.4 | DEC-013, FR-AST-* |
| 履歴の目印 | `owl label` | `AttachLabel`（6.14.1） | FR-VER-001 |
| 電子取引データの保存と検索 | `owl evidence add --electronic` → `owl compliance status` → `owl evidence search` | 保存区分・保存措置・評価（6.20） | UC-016, FR-ETX-* |
| 税務調査向けの出力 | `owl compliance export --from --to --out` | 6.20.8 | UC-016, FR-INS-* |
| 保存期間の確認 | `owl compliance retention` | 6.20.5 | FR-RET-* |
| 規則の確認・再評価 | `owl compliance rules` / `owl compliance reassess` | 6.19 | FR-RUL-* |
| 保存先と所在 | `owl storage add / list / verify / locate` | 6.21, 9.12 | FR-STG-* |
| 端末の登録・失効 | `owl peer invite / join / list / revoke / rotate-keys / recover` | 6.22, 9.10.3, 9.8 | UC-017, FR-MEM-* |
| 同期 | `owl sync start / stop / status / conflicts / resolve / quarantine` | 9.11 | UC-015, FR-SYN-*, FR-DST-* |
| 原本の取得 | `owl evidence fetch` | 9.11.8 | FR-EVD-011 |
| バックアップ・復元 | `owl backup` / `owl backup verify` / `owl restore` | 9.14 | UC-014, AC-091 |
| データ移行 | `owl migrate --to 2` | 9.16 | DR-042 |
| 例外的な削除 | `owl redact` | 9.15 | DEC-022, DEC-031 |

## 10.2. 影響確認（プレビュー）

重要な変更（訂正・取消・改訂・消込の取消・締め・期間再開・関連付けの訂正・報告版の修正・端末の失効・例外的な削除）は、実行前に影響を表示する（UX-010）。

```haskell
impact :: Context -> Command -> BookState -> Either DomainError Impact
impact ctx cmd s = do
  accepted <- decide ctx cmd s
  let s' = foldl' (applyEvent provisionalHeader) s (events accepted)
  pure Impact { diff = semanticDiff WholeBook (s, current) (s', provisional)
              , affected = affectedEntities s s'      -- 債権債務・消込・照合・資産・判断・報告・締め済み期間
              , notices = notices accepted }
```

影響確認は意味的差分（6.14.4）の再利用であり、専用の影響計算ロジックを持たない。表示項目は FR-COR-007, FR-COR-008, FR-EVT-008, FR-DEC-010, FR-MAT-005 の列挙に対応する：残高の増減、財務要素の増減、影響を受ける未消込明細・消込・照合（陳腐化）・資源・判断（要再判断）・確定報告・締め済み期間。

- 端末が対話可能で `--yes` がない場合：影響を表示して確認を求める。
- 端末が対話不能で `--yes` がない場合：影響を表示して `E-CLI-002 ConfirmationRequired` で終了する（UX-011）。
- `--dry-run`：影響を表示して何も書かずに終了する。

## 10.3. 実行文脈の生成

| 項目 | 取得元 |
| --- | --- |
| `ctxNow` | システム時計（UTC） |
| `ctxActor` | この端末に有効なサインインのセッションがあれば `SignedIn`（6.25.3）。なければ、端末の利用者設定の既定の Actor（または `--as <Actor>`）の `Registered`。登録した利用者がいなければ `OWL_USER` → OS のユーザー名の `Declared`。承認を求める操作と `--approve` では、パスキーによる本人確認の後に `Approved` にする（6.25.2, 6.25.10） |
| `ctxPeer` | 端末の Peer ID（利用者のデータフォルダの `owl/device-id`、9.1） |
| `ctxEpoch` | 正本の Membership の現在の Epoch |
| `ctxIds` | UUIDv7 の無限列（時計＋`entropy`） |
| `ctxRules` | 正本に採用済みの法令の規則（`RuleSetAdopted`、6.19.1） |

テストでは固定時刻・固定主体・固定識別子列を与え、結果を完全に再現可能にする。

## 10.4. エクスポート

| 出力 | 形式 | 内容 | 要件 |
| --- | --- | --- | --- |
| `owl export journal` | CSV, JSON | 仕訳 ID、明細番号、会計日、科目コード・名、借方/貸方、金額、通貨、摘要、取引先 ID・表示名、由来の識別子（判断・事実・証憑） | FR-EXP-002, FR-MST-004 |
| `owl export report` | CSV, JSON, テキスト | 確定報告または指定の報告。ヘッダ（範囲・状態・方針・制約）を含む | FR-EXP-003 |
| `owl export trace` | JSON | ノード（識別子・種別・要約）と関係（6.13.1 の Edge）の一覧 | FR-EXP-004 |
| `owl export all` | JSON | 帳簿全体の現在状態 ＋ 関係 | FR-EXP-001 |
| `owl export inspection` | JSON, テキスト | 完全な税務調査向けの出力：会計記録・会計判断・税務判定（規則の版・出典・確認状態）・法定保存の評価・訂正の履歴・監査の証跡・要確認の項目。原本は含めず欠落として明示し、原本は `owl compliance export` の一式（同じ区画を `complete.json` として同梱）で渡す | FR-INS-005 |
| `owl export hledger` | hledger journal | 仕訳を hledger 形式で出す。借方を正・貸方を負の符号付き最小単位金額、科目は階層パス、下書きは `!`、貸借の合わない下書きは除外して件数を明示。摘要・科目名の区切り文字は置き換える | FR-INT-001, FR-INT-003 |
| `owl export advisor [書類]` | CSV, JSON, テキスト | 専門家に見せる資料（6.19.6）。要確認を先頭に、各数字に構成要素と導出方法を添える。書類の欄への対応付けは未確定として明記する | FR-RUL-007 |

- 範囲は `--period`（会計期間 `YYYY-MM`）/ `--from` / `--to`（会計日、両端を含む）/ `--at`（Tx 時点、その祖先までを再生）で指定する（FR-EXP-005）。仕訳と全体は `--account`（子孫を含む）・`--counterparty`、報告は `--account` でも絞れる。`report` の対象を省略すると範囲内の確定報告すべて、`trace` の対象を省略すると全体、指定すると到達できる記録だけを出す。
- 形式は `--format csv|json|text|hledger`（使える形式は出力ごと。既定は仕訳・報告が CSV、追跡・全体・完全版・専門家向け資料が JSON、hledger が hledger）。完全版・hledger・専門家向け資料は `--account`・`--counterparty` で絞れない（部分だけ出すと貸借や全体像が崩れるため、黙って無視せず拒否する）。`--out` を省略すると標準出力へ出す。書き先は既存ファイルを上書きせず、帳簿フォルダの中にも書かない。
- 文字コードは UTF-8（BOM なし）、改行は LF。金額は最小通貨単位の 10 進文字列（`amount_minor`）と通貨で表し、浮動小数点数や精度を失う JSON 数値にしない。識別子は正式な UUID で出す。CSV の文字列セルは表計算ソフトの数式注入を防ぐため、先頭の `=`・`+`・`-`・`@` に `'` を前置する（数値文字列はそのまま）。
- 証憑の原本と所在はどの出力にも含めない。全体（`all`）は仕訳・マスタ（科目・取引先・拠点）・確定報告・証憑メタデータ・関係を含み、含めていない集約は欠落として明示する。
- 分岐した帳簿では現在の状態が定まらないため、`--at` の指定がない出力は拒否する。
- CSV 等で出力できない情報（判断の根拠、関係）がある場合、出力の先頭コメントと標準エラーにその旨を示す（FR-EXP-006）。
- 出力物には「OWL 帳簿の写しであり正本ではない」ことを記載する（FR-INT-003）。
- 出力物に証憑の内容や履歴が含まれる場合は、実行時に明示する（NFR-SEC-006）。エクスポートは平文の出力であり、暗号化されないことを表示する。
- 税務調査向けの出力（`owl compliance export`）は 6.20.8 で定める。出力先フォルダには電子取引データ一覧（`index.csv`・`index.txt`）と照合済みの原本に加え、完全版の区画（`complete.json`）を同梱する。履歴を再生できなければ原本だけの一式を渡さず失敗する。
- hledger 形式（FR-INT-001）は Phase 15 で実装した（journal 形式は hledger.org の journal manual / SPEC-journal で確認、2026-12-19）。Beancount はその後とする（DEC-018）。外部形式からの再取込（FR-INT-004）は P2 とし、その際は失われた由来情報を「不明」として扱い、推測で補わない。
