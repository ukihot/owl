# 7. 整合性検証

## 7.1. 検証の入力

```haskell
data CheckInputs = CheckInputs
  { load :: LoadReport                                -- 読込時の検証結果（9.6）：目録の照合・復号・Tx DAG
  , lineage :: Lineage                                -- 末端の集合（分岐の有無）
  , quarantine :: QuarantineSummary                   -- 隔離中の件数と理由の種類（9.11.6）
  , locations :: [LocationView]                       -- 所在ごとの状態と最終確認日時（6.21）。未確認は Unknown
  , rules :: RuleSet                                  -- 採用済みの法令の規則（6.19）
  , today :: Day, now :: UTCTime }

checkBook   :: CheckInputs -> BookState -> [CheckResult]               -- owl check（21.3）
readiness   :: CheckInputs -> PeriodId -> BookState -> [CheckResult]   -- 締め準備（FR-CLS-001）
statusView  :: CheckInputs -> BookState -> StatusView                  -- owl status
```

いずれも純粋関数であり、IO で得た事実は `CheckInputs` として渡す。IO で得られなかった事実（保存先に到達できない、ハッシュ未照合、規則がない）に依存する項目は `NotChecked` とする。`NotChecked` を `Passed` にしない。Git の有無は検証の結果に影響しない。

## 7.2. 検証カタログ

区分は DEC-014 の 6 値に従う。**Error** は締めを阻害する不整合、**Warning** は理由付きの承認があれば締められる事項、**Info** は表示のみ、**Not Checked** は検証を実行していない項目（締めには理由付きの承認が必要）である。該当がなければ **Passed**、検証対象が存在しなければ **Not Applicable** となる。

| CHK | 内容 | 該当時の区分 | 不変条件・要件 |
| --- | --- | --- | --- |
| CHK-INT-01 | 貸借不一致の確定仕訳 | Error | INV-001, J1 |
| CHK-INT-02 | 存在しない・無効化済み（転記時点で）・集計科目への確定明細 | Error | INV-002, J4, A3 |
| CHK-INT-03 | 存在しない情報への参照 | Error | INV-003, FR-TRC-006 |
| CHK-INT-04 | 目録の不一致：Manifest の署名の失敗、末端の Tx の欠落・`TxDigest` の不一致、到達できる Tx の数の不一致、宣言されていない値のオブジェクトの欠落（9.4.2, 9.15） | Error | INV-004, INV-013, FR-VER-006 |
| CHK-INT-05 | 締め済み期間に会計日を持つ、締め後に記録された確定仕訳・消込 | Error | INV-005 |
| CHK-INT-06 | 過剰消込（発生側・解消側） | Error | INV-006, C2 |
| CHK-INT-07 | 二重取消、取消関係の不整合 | Error | INV-007, J8 |
| CHK-INT-08 | 転記キーの重複 | Error | INV-008, J7, AS3 |
| CHK-INT-09 | 補助元帳（未消込明細）と元帳の不一致 | Error | FR-OPN-008 |
| CHK-INT-10 | 他の帳簿 ID の混入 | Error | INV-016 |
| CHK-INT-11 | 機能通貨以外の金額 | Error | INV-017 |
| CHK-INT-12 | Tx DAG の分岐：競合がなく統合待ちのもの | Info | INV-015, FR-DST-006 |
| CHK-INT-16 | Tx DAG の分岐：競合（MG1〜MG3）があり、利用者の解決を待つもの。通常の記帳は続けられるが、締め・再開・方針・構成員・鍵の変更はできない | Warning | FR-DST-007〜009 |
| CHK-INT-17 | 復号・署名の検証ができないオブジェクト、親の欠落・循環・不正な統合 Tx | Error | NFR-SEC-016, DR-051 |
| CHK-INT-18 | 巻き戻しの疑い（自端末・他端末の Manifest の番号の後退、9.4.3） | Warning | FR-SYN-007 |
| CHK-INT-13 | 未完了の書込の残骸（一時ファイル）、正本に含まれない到達できない Tx（9.4.2） | Info / Warning | INV-014 |
| CHK-INT-14 | 循環・自己参照を禁止する関係の循環 | Error | FR-TRC-007 |
| CHK-INT-15 | 試算表の借方合計 ≠ 貸方合計、貸借対照表の等式不成立 | Error | INV-012, NFR-ACC-005 |
| CHK-MST-01 | 開設中事業所に主たる事業所がない・複数ある、または閉鎖日等の不整合 | Error | MS1, MS2 |
| CHK-MST-02 | 確定仕訳の明細・事実（全版）・証憑の未解決な事業所・取引先 ID、または明細の勘定科目にない補助科目 ID。事業所の会計日が開設・閉鎖日の範囲外（仕訳の事業所は P1） | Error | MS2, MS4, MS5, J13, J14 |
| CHK-MST-03 | 同一勘定科目内の補助科目コード重複（無効化済みを含む）。補助科目の必須設定は遡及しない（J13）ため、設定前の明細の指定漏れは検出対象にしない | Error | A8 |
| CHK-EVD-01 | 原本の最新の検証でハッシュが一致しない（`Corrupted`） | Error | INV-011, FR-EVD-003 |
| CHK-EVD-02 | 原本のすべての所在が `Missing`、または紛失の宣言 | Warning | FR-EVD-008 |
| CHK-EVD-03 | 証憑要求の対象で証憑・Waiver がない | Warning | FR-EVD-007 |
| CHK-EVD-04 | 一度も検証していない原本、最終確認が古い原本（確認日時を示す） | Not Checked | AC-048, FR-STG-003 |
| CHK-EVD-05 | 抽出したままで確認していない記載事項（6.3.2） | Warning | FR-EVD-010 |
| CHK-OBS-01 | 未解決の観測情報 | Warning | FR-MAT-006, FR-CLS-002 |
| CHK-OBS-02 | 確認待ちの重複候補 | Warning | FR-MAT-003 |
| CHK-EVT-01 | 下書きの経済的事実 | Warning | FR-CLS-002 |
| CHK-DEC-01 | 判断のない確定事実、提案のまま未確定の判断 | Warning | FR-CLS-002 |
| CHK-DEC-02 | 要再判断（事実の改訂・取消、判断の改訂が仕訳に未反映） | Warning | FR-EVT-008, FR-DEC-010 |
| CHK-JNL-01 | 期間内の下書き仕訳（未転記） | Error | FR-CLS-002 |
| CHK-REC-01 | 照合対象科目で、期間を対象とする確定照合がない | Not Checked | FR-REC-010 |
| CHK-REC-02 | 説明されない照合差異、未照合明細 | Warning | FR-REC-004, FR-REC-005 |
| CHK-REC-03 | 陳腐化した照合 | Warning | FR-REC-008 |
| CHK-REC-04 | 外部明細の対象期間の欠落 | Warning | FR-REC-010 |
| CHK-AST-01 | 期間の償却予定に対応する確定償却がない（未実行の必須決算処理） | Warning | FR-CLS-002, FR-AST-009 |
| CHK-AST-02 | 資産台帳の帳簿価額と元帳残高の不一致 | Error | FR-AST-014 |
| CHK-AST-03 | 資産科目上の、資源に結び付かない金額 | Info | FR-AST-014 |
| CHK-COR-01 | 締め済み期間に影響する訂正（前期間の訂正）の存在 | Info | FR-COR-008, FR-COR-009 |
| CHK-POL-01 | 手動判断（方針外の処理）の存在 | Info | FR-POL-006 |
| CHK-OPN-01 | 正常な未決済債権債務、期日超過 | Info | FR-CLS-004, FR-OPN-005 |
| CHK-CHG-01 | 重要と判断した過年度誤謬に、修正再表示の報告版がない | Warning | FR-CHG-004 |
| CHK-CHG-02 | 過年度誤謬の評価に重要性の判断がない | Warning | FR-CHG-004 |
| CHK-PRS-01 | 保存区分が未分類（`PendingClassification`）の証憑 | Warning | FR-PRS-001 |
| CHK-PRS-02 | 法定保存の評価が `NonCompliant` | Warning | FR-PRS-005 |
| CHK-PRS-03 | 法定保存の評価が `NeedsReview`・`NotEvaluated`、または規則の版の更新で再評価していない | Not Checked | FR-PRS-005, FR-RUL-004 |
| CHK-PRS-04 | 保存期限を過ぎた原本（削除の候補。自動では削除しない） | Info | FR-RET-004 |
| CHK-STG-01 | 到達できない保存先（確認日時を示す） | Warning | FR-STG-003 |
| CHK-STG-02 | 保存先の保持機能が未確認 | Info | FR-STG-006 |
| CHK-STG-03 | 保存先にあるがどの Tx からも参照されない原本（取込の中断の残骸、9.12.2） | Info | INV-014 |
| CHK-TXP-01 | 期間に対応する課税期間の属性・消費税の計算方式の記録がない、または適用可否が `NeedsReview` | Warning | FR-TXP-002, FR-TXP-003 |
| CHK-RUL-01 | 判定に使った規則が `Draft`、または規則の欠落・重複（`RuleGap`） | Not Checked | FR-RUL-003 |
| CHK-SYN-01 | Quarantine に検証で失敗したデータがある（Equivocation を含む） | Warning | FR-SYN-005, FR-DST-010 |
| CHK-SYN-02 | 端末が使う鍵の版が、失効の後に更新されていない | Error | FR-MEM-004 |

## 7.3. 状態表示との関係

`owl status` は上記のうち高速に評価できる項目（原本のハッシュの照合を除く）を評価し、要件定義書 17.3 の分類（Observations / Accounting / Evidence / Open items / Reconciliation / Integrity / Preservation / Sync）に集約して表示する。Preservation は CHK-PRS・CHK-STG・CHK-TXP・CHK-RUL を、Sync は CHK-INT-12・16・18 と CHK-SYN を表示する。法令に基づく判定には、規則の確認状態（6.19.3）を添える。各項目の状態語（`PASSED` / `INFO` / `WARNING` / `ERROR` / `NOT CHECKED` / `N/A`）を必ず表示し、次の行動（UX-005）を項目ごとに示す。
