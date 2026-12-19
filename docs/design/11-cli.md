# 11. CLI

## 11.1. 原則

- 形式：`owl <名詞|動詞> [下位コマンド] [引数] [オプション]`。オプション名は全コマンドで同じ意味に統一する（`--date`, `--reason`, `--as-of`, `--at`, `--period`, `--json`, `--yes`, `--dry-run`）（UX-001）。
- すべてのコマンドに `--help` と使用例を付ける。`owl help <topic>` で概念（観測情報・事実・判断・仕訳の違い等）を説明する（UX-002）。
- 出力は「概要 → 詳細」の段階表示とし、詳細は `--verbose` または識別子を指定した `owl show` で得る（UX-006）。
- 状態は必ず語で示し、色は補助とする（`PASSED`/`INFO`/`WARNING`/`ERROR`/`NOT CHECKED`/`N/A`）。`NO_COLOR` 環境変数、`--no-color`、非端末出力では色を使わない（UX-009）。
- `--json` は機械可読な安定した出力を返す（UX-011）。
- 対話と非対話（DEC-003）：必須項目が不足し、端末が対話可能で `--no-input` がない場合は質問で補う（`owl add` 等）。非対話時は不足項目を列挙して `E-CLI-001` とする。確認（10.2）も同じ規則に従う。
- 表示言語は英語と日本語（DEC-020）。保存済み設定、`OWL_LANG`、`LANG`、`LC_ALL` の順で決め、既定は英語とする（11.7.2）。文言は `messages/` の JSON 定義にだけ置き（DEC-040）、`--json` の出力とエラーコードは言語によらず同一とする。
- 標準出力・標準エラーは UTF-8 に固定する（Windows コンソールを含む）。

## 11.2. コマンド体系

| コマンド | 下位コマンド・主な引数 | 主な要件 | 優先 |
| --- | --- | --- | --- |
| `owl init <dir>` | `--name --entity --fy-start --chart jp-sole-proprietor --policy owl-jp-ifrs-oriented --office-name --office-address --office-opened-on`。初回拠点を主たる拠点として作成し、組織・最初の端末・鍵を作り、復旧コードを表示する | FR-BOOK-001, FR-MST-001, UC-001 | P0 |
| `owl master office` | `add / list / show / change <OFF> --reason / set-primary <OFF> --reason / close <OFF> --date --reason` | FR-MST-001 | P0 |
| `owl master counterparty` | `add / list / show / change <CP> --reason / deactivate <CP> --reason / reactivate <CP> --reason` | FR-MST-004 | P0 |
| `owl master list` | `office / accounts [--element] / counterparty / template`。科目は会計要素別・親子・コード順に表示する | FR-MST-002, FR-MST-006 | P0 |
| `owl taxpayer` | `register / show / profile add|correct <課税期間> / method select <課税期間> <方式> / history` | FR-TXP-* | P0 |
| `owl status` | `[--period]` | UX-004, UX-005, 17.3, FR-BOOK-005 | P0 |
| `owl account` | `add / list / show / tree / balance [--subaccount <SUB> | --all-subaccounts] / rename / move / deactivate / reactivate / subaccount add|list|show|change|deactivate / subaccount-requirement <科目> required|optional` | FR-ACC-*, FR-MST-002〜003 | P0 |
| `owl period` | `list / add-year / reopen <period> --reason` | FR-PRD-*, FR-CLS-017 | P0 |
| `owl policy` | `show / list / adopt --effective-from --reason` | FR-POL-* | P0 |
| `owl opening` | `--line <科目>[:<SUB-ID>]:<dr|cr>:<金額>[:<CP-ID>[:期日]] … --evidence / --waive-evidence` | FR-BOOK-004, FR-MST-003〜004 | P0 |
| `owl evidence` | `add <file> [--kind --electronic --counterparty <CP> --link <ID>] / list / show / search --date --amount --counterparty / counterparty <EVD> <CP> --reason / confirm-fields / link / unlink / supersede / withdraw / waive <ID> --not-required|--unobtainable|--not-yet|--lost|--legal-exception --reason / fetch <EVD> [--from <peer>]` | FR-EVD-*, FR-ETX-003, FR-MST-004 | P0 |
| `owl import` | `<csv> --profile <name> [--account --from --to] / profile add|list|show / list / show <IMP>` | FR-IMP-* | P0 |
| `owl match` | `[OBS]`（未解決一覧・候補）`/ confirm OBS EVT / reject / duplicate / ignore / unresolve` | FR-MAT-* | P0 |
| `owl add <kind>` | `--date --amount --counterparty <CP> --desc [--from OBS] [--evidence EVD] [--draft] [--entry … --post]`。未登録の相手方は先に登録して ID を選ぶ | FR-EVT-*, FR-MST-004, 7.1 | P0 |
| `owl event` | `show / edit / confirm / revise / retract / link` | FR-EVT-* | P0 |
| `owl decide <EVT…>` | `--entry <借方科目>=<貸方科目>[:金額] | --line … | --no-entry` `--treatment --reason --estimate --manual --propose --post` | FR-DEC-* | P0 |
| `owl review` | 未確定事項（下書き事実・提案判断・要再判断・不正な下書き仕訳）の一覧と確定 | FR-DEC-007, FR-DEC-008, 7.2 | P0 |
| `owl journal` | `new / edit / discard / show / list`。明細は勘定科目と任意の補助科目・取引先 ID を指定。P1 の拠点付与は `new` 時に `--office <OFF>` を指定 | FR-JNL-007, FR-JNL-009, FR-MST-001, FR-MST-003〜004 | P0（拠点付与は P1） |
| `owl master template` | `add / list / show / change <TPL> --reason / deactivate <TPL> --reason / reactivate <TPL> --reason / apply <TPL> [入力欄で修正]` | FR-MST-005 | P1 |
| `owl post` | `<JE…> | --all-valid [--period]` | FR-JNL-* | P0 |
| `owl reverse <JE>` | `--date --reason [--cascade]` | FR-COR-001, FR-COR-006 | P0 |
| `owl amend <ID>` | 種別で振り分け：JE→訂正・差額修正（`--method correct|adjust`）、EVT→改訂（`--corrects|--adds`、`--known-on`）、DEC→判断の改訂（`--change <変更区分>`、＋仕訳の訂正）、CLR→消込の訂正、OBS→関連付けの訂正 | FR-COR-*, FR-CHG-001, FR-EVT-007, FR-DEC-009, FR-CLR-010 | P0 |
| `owl assess` | `error <ID…> / materiality <ASM…> / confirm / supersede / withdraw / show` | FR-CHG-002〜004 | P0 |
| `owl items` | `[--account --counterparty --overdue --as-of --at --all]` | FR-OPN-* | P0 |
| `owl asset` | `register / establish / list / show / schedule / depreciate --period / revise / dispose` | FR-AST-*, DEC-013 | P0 |
| `owl clear` | `<解消明細> --to <発生明細>=<金額> … [--date] / cancel <CLR> --reason / candidates <明細>`（候補は P1） | FR-CLR-* | P0 |
| `owl reconcile` | `start <科目> --until <日> [--balance] / pair / unpair / justify / confirm / show` | FR-REC-* | P0 |
| `owl show <ID>` | 任意の識別子の詳細 | UX-014 | P0 |
| `owl find` | `--date --amount --account --counterparty --text --kind` | UX-013 | P0 |
| `owl log [ID]` | Tx の履歴（統合 Tx・解決 Tx・除外した Tx・端末を含む） | FR-HIS-001, FR-HIS-002, FR-DST-006 | P0 |
| `owl label` | `<name> [TX] / list` | FR-VER-001 | P0 |
| `owl trace <ID>` | `[--up|--down]` 由来と訂正の連鎖を直線的に表示 | FR-TRC-011, 17.7 | P0 |
| `owl graph <ID>` | `--depth --relations --kinds --period --as-of --at --limit` | FR-GRP-* | P0 |
| `owl explain` | `<ID> | balance <科目> [--as-of] | figure <報告> <行>` | FR-TRC-013, FR-TRC-014, 17.5 | P0 |
| `owl diff <A> [<B>]` | `[--period]`（B の既定は現在の状態） | FR-DIF-*, 17.6 | P0 |
| `owl check` | `[--fast]`（原本のハッシュの照合を省略し、その項目を NOT CHECKED と表示）`[--adopt]`（9.4.2） | 21.3 | P0 |
| `owl close` | `<period> | --year <FY>` `[--dry-run] [--ack <CHK>=<理由> …]` | FR-CLS-* | P0 |
| `owl report` | `tb | bs | pl | journal | ledger <科目>` `[--period --as-of --at --known-at --include-drafts --compare --finalize --office <OFF> --dept <DPT> --dim <DIM>=<値>]` `/ show <RPT> [--verify] / approve <RPT> / issue <RPT> --channel --to / restate|retro|reclassify <RPT> …` | FR-RPT-*, FR-HIS-014, FR-MST-001, FR-MGT-001, FR-MGT-002 | P0（restate・retro・reclassify・`--office`・`--dept`・`--dim` は P1） |
| `owl dim` | `add <名前> / value add|change <DIM> / require <科目> <軸> required|optional|unused / retag <JE>:<明細> --office --dept --dim --reason / show <DIM> [--as-of --at]` | FR-MGT-001 | P1 |
| `owl dept` | `add / close <DPT> / tree [--as-of] / hierarchy adopt --effective-from --parent <DPT>=<DPT> … --reason` | FR-MGT-002 | P1 |
| `owl recur` | `add --template <TPL> --every month|week|year --from [--to] / list / due [--until] / draft <RCR> [--until] / change <RCR> --amount --from / stop <RCR> --reason` | FR-MGT-003 | P1 |
| `owl reversal` | `list [--period] / draft [--period]`（仕訳の予定は `owl journal --reverse-on <日>`） | FR-MGT-004 | P1 |
| `owl budget` | `add <期間> --edition <名前> --line <科目>[:<軸>]=<金額> … / variance [--edition --period --dim]` | FR-MGT-005 | P2 |
| `owl alloc` | `rule add|adopt / preview <ALC> --period / draft <ALC> --period` | FR-MGT-006 | P2 |
| `owl forecast` | `run [--horizon --trials --seed --model km|survival --as-of --at --scenario <名前>] / validate [--origins --horizon] / settlement [--counterparty <CP>]` | FR-MGT-007, FR-MGT-009〜014 | P1（多状態・BSTS・階層ベイズは P2） |
| `owl sandbox` | `new [--from <TX>] / list / switch <SBX> / diff <SBX> / discard <SBX>` | FR-MGT-008 | P1 |
| `owl export` | `journal \| report [REPORT] \| trace [ID] \| all` `[--format csv\|json\|text] [--out NEW_FILE] [--period YYYY-MM \| --from DATE --to DATE] [--at TX] [--account ACCOUNT] [--counterparty CP]` | FR-EXP-* | P0 |
| `owl compliance` | `status [--evidence EVD | --period] / retention [EVD] / rules [--show <rule>] / reassess [--scope] / export --from --to --out [--format csv|text]` | FR-PRS-*, FR-ETX-*, FR-RET-*, FR-RUL-*, FR-INS-* | P0（完全な出力は P1） |
| `owl storage` | `add <種類> <場所> [--encrypt] / list / show / verify [--evidence --storage] / locate <EVD> / retire` | FR-STG-* | P0（ローカル）、P1（NAS・S3） |
| `owl peer` | `invite [--listen アドレス] [--address アドレス] [--role owner\|bookkeeper\|viewer] / join <コード> / list / show [<peer>] / role <peer> <役割> / revoke <peer> --reason <理由> / rotate-keys / recover`（`show` の省略時は自端末。`<peer>` は短縮 ID でもよい） | FR-MEM-* | P0 |
| `owl actor` | `setup / invite <表示名> [--role owner|member] / invite --passkey-for <Actor> / join <コード> / list / show <Actor> / role <Actor> <役割> / retire <Actor> --reason / passkey revoke <Actor> <パスキー> --reason / policy require|optional`。承認を求める操作は QR を表示してスマートフォンでの本人確認を待つ。`setup <表示名> [--passkey] [--label ラベル] [--require-approval]` は最初の Owner の登録と、任意でパスキーの登録・承認必須への切替まで行う。`join <コード> [--label ラベル]`。任意の承認（`--approve`）は未実装 | FR-ACT-* | P1 |
| `owl signin` / `owl signout` / `owl whoami` | この端末でのサインイン（`signin [<Actor>]`）・サインアウト・今の主体と種類とセッションの期限 | FR-ACT-010 | P1 |
| `owl serve` | `[--book <dir>] [--listen <アドレス>] [--dial <アドレス>]…`。同期のプロセスを前面で動かし、状態が変わるたびに示す。Ctrl+C か `owl sync stop` で終わる（9.9.1） | FR-SYN-009, FR-DST-002 | P0 |
| `owl sync` | `start / stop / status / conflicts / resolve --keep <系列> --reason / quarantine [--discard <id>]` | FR-SYN-*, FR-DST-* | P0 |
| `owl backup` | `<dest> [--with-originals] / verify <path>` | NFR-BKP-*, 9.14 | P0 |
| `owl restore` | `<backup> <dir>` | NFR-BKP-003〜005 | P0 |
| `owl migrate` | `--to 2 [--dry-run]` | DR-042 | P0 |
| `owl cache` | `rebuild` | DR-054 | P0 |
| `owl redact <ID>` | `--field <名前> | --original` `--reason` | DEC-022, DEC-031 | P0 |
| `owl unlock --force` | 残留ロックの解除 | 9.5 | P0 |

要件定義書 17.2 の候補はすべて同名で採用した。`review` は判断と未確定事項の確認、`sync` は同期の開始・停止・状態・競合の解決、`peer` は端末の登録と失効である。Git を操作するコマンド（commit・tag・merge）は持たない。操作体験は Git に倣うが、Git と互換にはしない（DEC-003, DEC-024）。

## 11.3. 識別子の入力

- 識別子は完全な UUID、表示形式（`JE-3f9a2c71`）、または末尾 6 桁以上の一意な省略形で指定できる（5.2）。
- 勘定科目は科目コード、科目名、`AC-…` のいずれでも指定できる。曖昧な場合は候補を列挙してエラー。補助科目・取引先・拠点も入力時に一意な項目を選び、記録には ID を保存する。`--counterparty` は自由記述欄ではなく Counterparty ID の選択である。
- 仕訳明細は `JE-…/<n>` で指定する。
- 出力に表示した識別子は、そのまま他のコマンドの引数に使える（UX-014, UX-015）。

## 11.4. 出力

要件定義書 17.3〜17.7 の表示例を標準形とする。識別子の形式のみ本書 5.2 に従う。以下は会計グラフの例（17.4 に対応）。

```
$ owl graph JE-219e2d23/2

● EVD-f26e86ff  Invoice                       JPY 1,000,000
│
● EVT-94eaaa2a  Purchase: equipment            2027-01-10
│
● DEC-114e25e8  Recognized as PPE (CapitalizePPE)
│                 Policy: owl-jp-ifrs-oriented@1
│
● JE-219e2d23/2 Payable recognized  [未払金 Cr] JPY 1,000,000
│
├──● CLR-5978f719  Clearing 2027-02-28          JPY   600,000
│  ├── JE-114e25e8/1  Payment [未払金 Dr]
│  └── OBS-85762cb6   Bank 2027-02-28  -600,000
│
├──● CLR-2f668de9  Clearing 2027-03-31          JPY   400,000
│  ├── JE-0e9cc954/1  Payment [未払金 Dr]
│  └── OBS-6745a960   Bank 2027-03-31  -400,000
│
◆ FULLY CLEARED
  Original     JPY 1,000,000
  Cleared      JPY 1,000,000
  Outstanding  JPY         0
```

由来に欠落がある場合は、該当ノードに `? MISSING EVIDENCE` のように語で示す（FR-TRC-025）。

## 11.5. エラー表示

UX-012 の 4 項目（何が・どの情報が・なぜ・何をすべきか）を固定の構成で表示する。

```
error[E-JNL-001]: journal entry JE-219e2d23 is not balanced
  what : debit 1,000,000 JPY / credit 900,000 JPY (difference 100,000 JPY)
  why  : a posted journal entry must have equal debit and credit totals
  fix  : owl journal edit JE-219e2d23   (add or correct a line)
```

エラー出力には識別子と、原因の理解に必要な数値のみを含め、摘要・取引先・証憑の内容等は `--verbose` 指定時のみ表示する（NFR-SEC-007）。秘密鍵・招待コード・Exporter の値は `--verbose` でも表示しない。

法令に基づく判定の出力（`owl compliance`・`owl taxpayer`・`owl status` の Preservation 欄）には、規則の版・出典・一次資料の確認日を必ず表示する（6.19.3）。

```
$ owl compliance status EVD-5b7c20d9
EVD-5b7c20d9  Invoice (electronic transaction)            NEEDS REVIEW
  obligation   OBL-81d2e6b4  electronic transaction data (retention: owl compliance retention)
  satisfied    original stored (LOC-93b0c5e2, verified 2027-03-01 09:00)
               search: date / amount / counterparty
  unsatisfied  tamper prevention: no measure recorded
  rules        retention.individual.etx 第 1 版
               国税庁 電子帳簿保存法一問一答（問 xx） · 一次資料で確認（2026-12-04）
  note         this assessment is not a determination by the tax authority
```

## 11.6. 終了コード

| コード | 意味 |
| --- | --- |
| 0 | 成功（`check` / `status`：Error・Warning・Not Checked なし） |
| 1 | `DomainError`（不変条件違反等）、`check`：Error あり |
| 2 | 引数の誤り |
| 3 | `check`：Warning または Not Checked のみ（Error なし）。`sync status`：指示なしに終わっている、通信に失敗している、状態を読めない |
| 4 | `InfrastructureError`（ロック、読込不能、形式未対応、書込失敗、復号・署名・鍵、保存先、IPC、ネットワーク） |
| 5 | 確認が必要（`--yes` なしの非対話実行） |
| 70 | 実行時例外（内部エラー。3.6） |

## 11.7. TUI

対話画面を Brick で提供する（`owl [帳簿のフォルダ]`）。CLI と同じユースケース（Application の Port）を呼び、業務規則を持たない。

| 部品 | 責務 | モジュール |
| --- | --- | --- |
| Controller | 入力欄の文字列を読み取り、リクエスト DTO にしてユースケースに渡す。止めるのは日付・金額・選択肢として読めない入力だけで、値の妥当性はドメインが判断する | `Interface.Controller.<コンテキスト>.<ユースケース>` |
| Presenter | レスポンス DTO・失敗・読み取りモデルを表示用の値にする。失敗はコード・何が起きたか（どの明細・どの科目か）・なぜ・どう直すかで示す（11.5）。文言は `Catalog.Failure.<コンテキスト>` に置き、文言がまだない規則は規則の名前を示す。科目はコードと名前、記録は短縮 ID で示し、摘要・取引先名は出さない（NFR-SEC-007） | `Interface.Presenter.<コンテキスト>.<ユースケース>` |
| View | 表示用の値を Brick の部品にする。判断も変換も持たない | `Interface.View.<コンテキスト>.<画面>` |
| OpenBook | IO の外殻。帳簿を読み込み、時計・時間帯・UUIDv7・主体をユースケースに渡し、確定した Tx を Canonical Store に追記する。読み込んだ時点の末端と違えば追記しない（E-STO-002）。分岐した帳簿には書き込まない（E-STO-004） | `Infrastructure.OpenBook` |

- 機能ごとに 1 モジュールとし、まとめファイルを作らない。テストも同じ単位で `test/Interface/...Spec.hs` に置く。
- 帳簿がまだなければ帳簿作成画面で初回拠点（名称・所在地・開設日を含む）も入力する。仕訳の一覧（`Query.JournalView`）から、取引の記録（`n`）・選んだ仕訳の取消（`r`）・設定（`s`、11.7.2）を行う。
- `m` は、文字を入力する画面（入力欄）を除くすべての画面からマスタ画面を開く共通キーとする。入力欄では `m` を文字として受け取る。設定の画面から開くと、編集中の設定は保存せずに捨てる。マスタ画面は拠点・科目（会計要素別）・取引先・仕訳辞書のタブを持ち、`Tab` / `Shift+Tab`（`→` / `←` も同じ）で切り替え、端では反対の端に戻る。開いたときは科目のタブを選ぶ。`Esc` / `m` で仕訳の一覧に戻る。仕訳辞書のタブでは、追加・変更・使用の停止と再開に加え、`a` で選んだ辞書を編集可能な下書きに展開する（金額・摘要・日付を入力欄で修正できる。確定はしない。MS8）。
- 画面下部のキー案内は、Controller が実際に受け付けるキー集合から生成する（`Controller.Keys.keyHints`、書式は `Catalog.Keys.hintLine`）。各画面の案内が受理キーと一致することをテストし、マスタ画面への `m` は入力欄を除く全画面で案内する（FR-MST-006）。
- キー処理は Brick の `Brick.Keybindings` で組む。画面ごとに「操作（`KeyEvent` の型）とその処理」の一覧を一つだけ持ち、`keyDispatcher` と下部の案内の両方をその一覧から作る。既定のキーと操作の説明は Catalog に置く。キーの衝突は `keyDispatcher` が `Left` で返すので、各画面で衝突がないことをテストする。
- マスタ画面では、選んだタブの項目を編集する（FR-MST-008）：`n` 追加・`e` 変更・`d` 使用の停止と再開（拠点は閉鎖）、拠点は `p` 主たる拠点にする、科目は `v` 移動・`b` 補助科目の追加・`o` 補助科目の指定。補助科目の行を選べば、変更・使用の停止は補助科目に対して行う。使える操作はタブごとに決め、使えない操作は受け付けず案内にも出さない。操作は選んだ項目の今の値を初期値にした入力欄（`Interface.Forms.masterForm`）を開き、閉じると同じ行を選んだマスタ画面に戻る。
- マスタの項目を受ける入力欄（取引の記録の借方・貸方の科目と取引先、科目の追加・移動の親の科目、補助科目の追加の科目、拠点の閉鎖の後継）では、打った文字から始まる項目を欄のすぐ下に重ねて候補として示す（FR-MST-007、`Controller.Master.Lookup`・`Presenter.Master.Lookup`・`View.Master.Lookup`）。`↓` で候補に移り、`↑`/`↓` で選んで `Enter` で欄に入れ、`Esc` で欄に戻る。候補を選ぶ途中で文字を打てば欄の入力に戻る。`Ctrl+Space`（端末によっては `Ctrl+@` として届くので両方を受け付ける）で、そのマスタの全部の項目を画面の中央に重ねて開く（画面は移らず、入力中の値は保つ）。開いたときは打った文字から始まる最初の項目を選ぶ。どちらのキーも、マスタを受けない欄では受け付けず案内にも出さない。
- 列のある一覧（科目・取引先など）は `Brick.Widgets.Table` で描き、金額の列は右寄せにする。科目表は会計要素ごとに見出しの行を置き、親の下に子を字下げして並べ、補助科目は勘定科目の下に置く（`Query.MasterView`）。
- 消込を一緒に取り消すのは、入力欄で `yes` と答えたときだけとする（J10）。
- 拒否・保存の失敗では帳簿もセッションも変えず、原因と直し方を示す。

### 11.7.1. 通信の表示

画面の右下に、hushway の通信の様子（9.9.4 の `Telemetry`）を重ねて表示する（FR-SYN-009）。業務上の記録ではなく、保存しない。

- 最下行に hushway の状態を固定で表示する：待受中（認証済みの端末の数）・ネットワークに届かない・動いていない・停止した。停止したときは理由（使えない・待受できない理由・停止・IPC の確認の失敗・端末 ID を読めない）を示す。待受を確かめるまでは「動いていない」とし、届かない・止まった状態でも記帳は続けられることを添える（NFR-LOC-001）。不確かな状態を「接続中」と見せない（NFR-REL-005）。
- その上に出来事を 1 行ずつ流す。新しい行が下に入り、古い行は上へ押し上げられ、時間とともに薄くなって消える。同じ出来事は 1 行にまとめて回数を示す。行の数には上限がある。
- 同じ欄に、owl 自身が行った正本の確認（`Telemetry` の `Checked`）を流す。帳簿を開いたとき：全 Tx の `TxDigest` と親の連鎖の照合、自端末の Manifest（番号・末端・Tx の数）の照合、巻き戻しの有無、Manifest の更新前の Tx・帳簿に含めない Tx・中断の残骸、署名と暗号化がまだないこと。保存したとき：確定した Tx の `TxDigest` の先頭と新しい Manifest の番号。確かめられなかったこと（受け入れた番号の記録を読めない、など）を「問題なし」と見せない（NFR-REL-005）。判定は `Infrastructure.OpenBook` が読込・保存の結果から作る。
- 受け取った `Telemetry` は `Query.NetworkPulse`（純粋な畳み込み）でまとめ、`Interface.Presenter.Network.Pulse` が経過時間から薄さと文言を決め、`Interface.View.Network.Pulse` が右下のレイヤーとして描く。
- 時間の経過は Brick の独自イベント（`BChan`）で一定間隔に知らせる。`Brick.Animation` はフレームの列を状態に差し込む仕組みで、経過時間だけで決まるこの表示には使わない。
- 起動の引数：`owl [--offline | --network-demo] [--listen アドレス] [--dial アドレス]… [帳簿のフォルダ]`（`Interface.Cli`）。既定では hushway を起動し、`0.0.0.0:4433` で待ち受ける。`--dial` は起動時に接続する相手。アドレスはポート付きの IPv4（`192.168.1.20:4433`）か、角括弧で囲んだ IPv6（`[2001:db8::1]:4433`）で、IPv6 は最も短い形（RFC 5952）で表示する。ゾーン（`%eth0`）と IPv4 を埋め込んだ IPv6 は受け付けない。`--offline` は hushway を起動しない。読めない引数・組み合わせられない引数は、選んだ言語で理由と使い方を示して終わる（終了コード 2）。
- 何を流すか（hushway・偽の通信・なし）は起動の組み立て（`app/Main.hs`）が決め、画面には `NetworkFeed`（出来事と停止の理由を渡す関数）として渡す。画面は hushway を知らない（9.9.1）。
- `owl --network-demo` は偽の通信（`Infrastructure.NetworkDemo`）を流して表示を確かめる。このとき状態の行に `demo` と示し、本物の通信と区別する。
- 行が消えるまでの秒数は設定（11.7.2）で選ぶ。薄さはその秒数の 1/6・1/2・5/6 で一段ずつ変わる。
- 画面の遷移の待ち：画面の遷移のうち IO が要るもの（入力欄の送信と保存・設定の保存）は、画面のスレッドを止めずに別のスレッドで実行する（`Interface.Tui` の `transit`）。待つ間は、通信の行と状態の行の間に処理中の行を 1 行挟む。処理中の行は通信の出来事とは別の区画で、地の色を付けて区別し、薄くならない。スピナーと処理の名前（帳簿を作成中・取引を記録中・仕訳を取消中・設定を保存中）、1 秒を過ぎたら待った秒数を示す（`Interface.Catalog.Activity`・`Interface.Presenter.Activity`）。画面の中央には何も出さない。待つ間はキーを受け付けず、同じ操作を二重に送らない。終わったら、結果を終わった時点の画面の状態に当てる（待つ間に届いた通信の表示を失わない）。処理の中の不具合は画面のスレッドで投げ直し、最上位で止める（第 5 章の実行時例外）。IO の要らない遷移はその場で行う。

### 11.7.2. 設定と表示の言語

一覧で `s` を押すと設定の画面を開く（UX-019）。↑/↓ で項目を選び、←/→ で値を変え、Enter で保存し、Esc で保存せずに戻る。変えた値は保存の前から画面に反映し、その場で確かめられるようにする。

| 項目 | 値 | 既定 |
| --- | --- | --- |
| 言語 | English・日本語（言語の名前は、どの言語の画面でもその言語自身の表記で示す） | English |
| カラーテーマ | 燐光グリーン・アンバー・モノクロ（色のない端末でも、明るさと太さで区別できる。UX-009） | 燐光グリーン |
| 通信の表示の秒数 | 2・4・6・8・10・15・20・30 秒 | 6 秒 |

- 設定は端末ごと・利用者ごとの値で、帳簿（Canonical Store）には記録せず、同期もしない。秘密を含まない。保存先は利用者の設定のフォルダ（`XdgConfig`。Windows では `%APPDATA%\owl\settings.json`）で、版付きの JSON にし、一時ファイルに書いてから置き換える（`Interface.Preferences`）。
- 設定のファイルを読めなければ、そのことを知らせてから既定の設定を使う（NFR-REL-005）。保存に失敗したら、そのことを知らせ、選んだ設定は owl を終えるまで使う。
- 設定の画面は機能ごとのモジュールに分ける：`Controller.Preferences.Settings`（キー操作 → 設定の変更。値は端で反対の端に戻り、項目の選択は端で止まる）・`Presenter.Preferences.Settings`・`View.Preferences.Settings`。

**表示の言語（i18n）**：haraglide（DEC-040）を使う。文言の正本は JSON 定義で、型付きメッセージ関数をコンパイル時に生成する。生成コードはリポジトリに置かない。

- 文言は `messages/<コンテキスト>/<機能>/{en,ja}.json` に置き（ベースは英語）、`Interface.Catalog.<コンテキスト>.<機能>` のラッパーが haraglide の dispatcher 生成関数を言語（`Interface.Catalog.Language`）で引く。訳し漏れ・余分なキー・パラメータ不一致は生成時のエラーになる。ある言語に文言がないとき、黙って別の言語で表示することはない（未訳は `$fallback` の明示宣言だけを許すが、現行カタログでは使わない）。
- **Controller・Presenter・View と Interface 直下の Forms・Maintenance・Tui には文字列・文字のリテラルを書かない。** 文言は Catalog ラッパーから、入力する語（`yes`・`purchase` などの選択肢と既定値）は `Interface.Catalog.Token` から取る。CLI オプション名・環境変数名の構文リテラルだけ許容する。この規則はテスト（`Interface.LiteralSpec`）で検査する。Catalog 配下（生成スプライスとラッパー）と Cli（構文の定義）・Preferences（保存形式のキー）は検査対象外。
- 言語決定は入口で一度だけ行う：保存済み設定があればそれを優先し、なければ環境（`OWL_LANG`、`LANG`、`LC_ALL`）から haraglide の `resolveLocale` で解決し、最後は英語（`Interface.Preferences.resolveLanguage`）。CLI・TUI・起動失敗の表示はすべて同じ経路を通る。設定ファイルが読めないときは知らせてから既定値（言語は環境由来）を使う。
- 入力する語・識別子・記録の内容は言語に依存させない。言語を変えても同じ語で入力でき、帳簿の記録は変わらない。入力欄は表示名ではなく機能ごとの型（`BookField`・`TransactionField`・`ReversalField`）で識別する。エラーコード・規則名・CLI 書式も言語によらない。
- 金額・日付・短縮 ID 等の整形は表示層の責務で、整形済み文字列（または数値）を型付きパラメータとして渡す。ドメイン層に haraglide 依存を持ち込まない。
- 採らなかった方式：shakespeare-i18n（文言がない言語を別の言語に黙って置き換える。依存が重い）、hgettext（C の libintl に依存し、Windows での導入が重い。メッセージが型付きでない）、i18n（実行時に .po を読む。型付きでない）、言語ごとの全域関数の手書き（訳し漏れ検出が `-Wall` 警告止まりで、翻訳者がコードを触る必要がある）。

### 11.7.3. 処理時間の表示

操作を終えたら、右下の処理中の行を完了の行に変え、処理の名前・かかった秒数（照会なら件数も）を示す（UX-020）。例：「取引を記録しました · 0.12 秒」「仕訳 300 件 · 0.04 秒」。完了の行は通信の行と同じく時間とともに薄くなって消え（秒数は 11.7.2 の設定）、処理中の行と同じ区画に置く。文言は `Interface.Catalog.Activity`、秒数の書式は `Interface.Presenter.Activity` が持つ。

処理時間は会計業務の要件ではなく表示のための値なので、ドメイン層・アプリケーション層に計測を持ち込まない。帳簿に記録せず、同期せず、ログにも出さない。値は処理の名前・件数・時間だけで、記録の内容を含まない。

- **全体の時間**：計測の関数は一つだけ置く（`Infrastructure.Timing.timed :: NFData a => IO a -> IO (a, Elapsed)`）。時計は基盤層の責務なのでここに置き、単調な時計（base の `GHC.Clock.getMonotonicTimeNSec`）を使う。記録日時に使う時計とは別物で、壁時計の巻き戻しに影響されない。プレゼンテーション層（TUI の `transit`・CLI の入口）が、ユースケースや照会の呼び出しをこの関数で囲む。
- **遅延評価**：結果を `evaluate . force`（deepseq）で最後まで評価してから時計を止める。そうしないと、計算の一部が計測の後（表示のとき）に行われ、短く見える。このため、プレゼンテーション層に返すレスポンス DTO と読み取りモデルは `NFData` を導出する（`deriving anyclass (NFData)`、`Generic` 経由）。
- **内訳**：Canonical Store の読み込み（読み出し・復号・署名の検証）・イベントの再生・保存は基盤層が段階ごとに測り、操作ごとの受け皿（`Infrastructure.Timing` の `TimingSink`）に書く。受け皿は起動の組み立てがプレゼンテーション層と基盤層に渡し、アプリケーション層とドメイン層は知らない。照会（`Query.*`）は純粋なので、プレゼンテーション層が呼び出しを囲んで測る。完了の行には、測った段階だけを括弧で添える（例：「· 0.12 秒（読込 0.03 · 保存 0.08）」）。測っていない部分を推定で埋めない。
- hushway が送る通信の出来事（9.9.4 の `Telemetry`）とは別の概念で、型も表示の区画も混ぜない。

### 11.7.4. サインインと主体の表示（P1）

利用者の本人確認（6.25）の画面。文言は `Catalog.Actor.*` に置く。

- **起動時**：端末の利用者設定に既定の Actor があり、その Actor がパスキーを持ち、有効なセッションがなければ、帳簿を開いた後にサインインの画面を重ねる。QR（`Infrastructure.Passkey` から受け取った行列を View が描く）と、スマートフォンの進捗（QR を読み取るのを待っている・近くにある・つながった）を示す。`Esc` で飛ばせる。飛ばしたとき・本人確認ができないときは理由を示し、`Registered` のまま仕訳の一覧に進む。
- **見出し**：画面の上部に、今の主体と種類を常に示す（「山田（サインイン中・18:30 まで）」「山田（本人確認なし）」「owner（名乗り）」）。種類の違いを色だけで示さない。
- **承認**：承認を求める操作の確定で、同じ QR の画面を重ね、何を承認するか（操作の種類と対象の短縮 ID）を示す。中断・拒否・時間切れは、理由を区別して示し、確定しない（AU5）。
- **キー**：仕訳の一覧から `i` でサインイン、`o` でサインアウト。キー案内は他の画面と同じく受理キーから作る。
- 設定（11.7.2）に、既定の Actor・起動時にサインインを求めるか・セッションの長さ（最大 12 時間）・TUI の終了でサインアウトするかを置く。端末ごとの値で、帳簿に記録しない。
### 11.7.5. 探索検索の画面

画面を開くと、探索検索の索引の準備を裏で始める（要件定義 FR-SRH-013）。記帳の操作は待たせない。

- 準備：`Interface.Tui` の索引の準備のスレッド（`indexing`）が、開いた帳簿の射影（`Query.ExploratorySearch.projectDocuments`）を、起動の組み立てが渡す `Indexer`（`Infrastructure.Shittaka.withSearch`）に渡す。準備の間は、右下の処理中の区画（11.7.1）に「探索検索の索引を準備中 加えた件数/対象の件数」をスピナーとともに出す。遷移の待ちと違い、キーは受け付ける。shittaka の準備完了（`Ready`）を受けたら行を消し、問い合わせの口を画面に渡す。
- 開く：仕訳の一覧で `/`。準備完了の前は開かず、準備中であることと進み具合を知らせる。準備に失敗していれば理由と、記帳と法定の検索は使えることを知らせる（FR-SRH-007）。索引にした射影が今の帳簿の射影と違えば（作り直しの知らせが届く前）、準備中として扱う（FR-SRH-006）。
- 画面：探す言葉の欄（1 行）と、その下に結果。Enter で検索し（遷移の待ちとして「探索検索中」を出す）、Esc で一覧に戻る。結果は `owl explore` と同じく、近似であること・鮮度（索引がこの帳簿の記録 N 件を反映していること）・候補（種別・短縮 ID・類似度・冒頭）の順に示す。候補は表示の前に今の射影と照合する。件数の上限は `owl explore` の既定と同じ 10。
- 作り直し：入力欄の送信で帳簿が変わり、射影も変わったら、索引の準備のスレッドに新しい射影を渡す。スレッドは開いていた口を閉じ（shittaka は索引を消して終わる）、新しい射影で準備をやり直す。
- 閉じる：画面を閉じるときは、索引の準備のスレッドが止まるのを待たない（shittaka の答えを待つ読み込みは中断できないため）。owl が終われば口が閉じ、shittaka は索引を消して終わる。

