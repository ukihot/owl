# 17. CLIおよびUX要件

## 17.1. 基本方針

OWLはCLIを主要な利用者インターフェースとする。

Gitに見られる、状態確認、履歴探索、差分確認および関係構造の把握という操作体験を参考とする。

CLIの利用にあたって、会計システムの内部実装に関する知識を利用者に要求しない。

### UX-001 操作体系の一貫性

コマンドの名称、引数、オプションおよび出力について、一貫性を持たせること。

### UX-002 操作の発見可能性

ヘルプ機能により、利用可能な操作とその使用方法を確認できること。

### UX-003 初期設定

新規利用者が、帳簿の作成から最初の会計記録まで到達できること。

初期設定において、実際には不要な技術設定を要求しないこと。

### UX-004 状態確認の中心化

利用者が帳簿の状態を確認するために、多数のコマンドを個別に実行する必要がないこと。

帳簿の現在の状態と、対応が必要な事項を一つの主要な操作によって確認できること。

### UX-005 次の行動の提示

未処理事項やエラーが存在する場合に、次に行うべき操作を把握できること。

### UX-006 情報の段階的表示

最初に重要な概要を表示し、必要に応じて詳細を確認できること。

情報量の多い会計情報について、最初からすべての内部情報を表示しないこと。

### UX-007 重要な関係の視覚化

会計情報の関係や履歴について、ツリー、インデント、接続線等を使用して理解しやすく表示できること。

### UX-008 読みやすさ

金額、日付、勘定科目、識別子、状態および関連情報について、識別しやすい表示を行うこと。

### UX-009 色への非依存

色を使用する場合でも、色のみを情報の識別手段としないこと。

色を使用できない端末でも、状態やエラーを確認できること。

### UX-010 確定前の確認

重要な変更、訂正、取消および締め処理について、実行前に影響を確認できること。

### UX-011 非対話的な利用

必要な情報があらかじめ指定されている場合は、対話操作を必要とせず実行できること。

スクリプト等による利用を妨げないこと。

### UX-012 エラーメッセージ

エラー発生時に、以下を理解できるようにすること。

- 何が発生したのか。
- どの情報が原因なのか。
- なぜ処理できないのか。
- 何を確認または修正すべきか。

### UX-013 検索

日付、金額、勘定科目、取引相手、識別子および取引内容などを用いて、会計情報を検索できること。

### UX-014 情報の再探索

表示された識別子を利用して、関連する会計情報を追加で探索できること。

### UX-015 安定した識別子

CLIに表示する会計情報の識別子について、利用者が継続して参照できること。

表示順序の変更などによって、参照対象が意図せず変化しないこと。

### UX-016 状態評価の透明性

帳簿の状態について、検証項目ごとの結果を確認できること。

根拠が不明確な総合点や進捗率のみによって、帳簿の正確性を表現してはならない。

### UX-017 自動化の透明性

システムが自動的に判断や関連付けを行った場合に、その理由を確認できること。

### UX-018 操作の効率性

日常的に繰り返す取引について、不必要な入力や確認を減らせること。

操作の簡略化によって、会計上必要な判断記録や追跡可能性を失ってはならない。

### UX-019 表示の言語と端末ごとの設定

画面の文言を、利用者が選んだ言語（日本語・英語）で表示できること。言語を切り替えても、入力する語・識別子・記録の内容は変わらないこと。

表示の言語・配色・通信の表示の長さなどの端末ごとの設定は、帳簿に記録せず、帳簿の同期の対象にしないこと。設定を読めない場合は、そのことを示したうえで既定の設定を使うこと。

### UX-020 処理時間の表示

操作を終えたとき、その操作にかかった時間を示すこと。一覧・検索などの照会では、件数も合わせて示すこと。処理の内訳（帳簿の読み込み・保存・照会など）を測った場合は、その内訳も示せること。

処理時間は表示のためだけの値であり、帳簿に記録せず、同期せず、ログにも出さないこと。会計上の判断に使ってはならない。

### UX-021 画面の下部の案内

TUI の各画面の下部に、その画面で使えるキーと操作を示すこと。案内に示すキーは、その画面が実際に受け付けるキーと常に一致すること（キーの割当てと案内を別々に書かない）。

一覧の画面からは、マスタの画面（FR-MST-006）・設定の画面へ移るキーを案内に示すこと。

## 17.2. 想定する操作体系

以下は利用者視点における操作体系の候補である。

コマンド名および引数の詳細は基本設計で定める。

| コマンド候補 | 目的 |
| --- | --- |
| owl init | 帳簿を作成する |
| owl status | 帳簿の現在の状態を確認する |
| owl add | 経済的事実を記録する |
| owl import | 外部情報を取り込む |
| owl match | 関連する観測情報や取引を確認する |
| owl review | 会計判断や未確認事項を確認する |
| owl post | 仕訳を確定する |
| owl clear | 債権債務等の消込を行う |
| owl reconcile | 外部情報と会計記録を照合する |
| owl show | 特定の会計情報を表示する |
| owl log | 会計情報の履歴を確認する |
| owl trace | 会計情報の由来や関連を追跡する |
| owl graph | 会計情報の関係構造を表示する |
| owl explain | 会計上の判断や金額の根拠を確認する |
| owl diff | 会計上の差分を確認する |
| owl amend | 会計情報の訂正を行う |
| owl reverse | 確定した会計処理を取り消す |
| owl check | 帳簿の整合性を検証する |
| owl close | 会計期間を締める |
| owl report | 財務情報を生成する |
| owl export | 外部利用のためのデータを出力する |
| owl sync | 端末間の同期の状態を確認し、同期を行う |
| owl peer | 同期する端末を登録し、失効させる |
| owl storage | 証憑の保存先と原本の所在を管理する |
| owl taxpayer | 納税者の属性と消費税の計算方式を管理する |
| owl compliance | 法定保存の状態、保存期間および法令の規則を確認する |
| owl backup | 帳簿をバックアップし、復元する |

すべての操作を独立したトップレベルコマンドとすることは要求しない。

操作体系の簡潔性と一貫性を優先し、必要に応じて統合する。

## 17.3. 帳簿の状態表示

帳簿の状態表示は、OWLにおける日常的な操作の中心として位置付ける。

以下のような情報を確認できること。

    $ owl status

    Book: my-business
    Period: 2027-02
    Currency: JPY

    Observations
      Imported                    128
      Unresolved matches            2

    Accounting
      Pending decisions             3
      Unposted journals             1

    Evidence
      Missing evidence              1

    Preservation
      Electronic transactions      42
      Needs review                  1
      Rules                         primary source checked, before professional review

    Sync
      Peers                         1 online, 0 offline
      Divergence                    none

    Open items
      Outstanding payables    400,000 JPY
      Outstanding receivables 120,000 JPY

    Reconciliation
      Bank balance          2,400,000 JPY
      Ledger balance        2,400,000 JPY
      Difference                    0 JPY

    Integrity
      Unbalanced entries            0
      Invalid references            0
      Duplicate postings            0

    Closing status: NOT READY

    Next actions:
      Resolve unmatched observations.
      Review pending accounting decisions.
      Confirm missing evidence.

上記は表示内容の例であり、レイアウトおよび文言の確定仕様ではない。

## 17.4. 会計グラフの表示

会計グラフでは、取引の発生から決済および消込までの経緯を把握できること。

以下は、未払金の発生から全額決済までを確認する場合の表示例である。

    $ owl graph AP-001

    ● EVD-001  Invoice
    │          JPY 1,000,000
    │
    ● EVT-001  Equipment acquired
    │
    ● DEC-001  Recognized as PPE
    │          Policy: IFRS-oriented-2027-v1
    │
    ● JE-001   Payable recognized
    │          JPY 1,000,000
    │
    ├──● CLR-001  Partial settlement
    │  │          JPY 600,000
    │  ├── JE-024
    │  └── BNK-024
    │
    ├──● CLR-002  Final settlement
    │  │          JPY 400,000
    │  ├── JE-039
    │  └── BNK-039
    │
    ◆ Fully settled

      Original amount    JPY 1,000,000
      Settled amount     JPY 1,000,000
      Outstanding        JPY         0

利用者は、表示された各識別子を起点として、さらに詳細な情報を確認できること。

## 17.5. 会計上の判断根拠の表示

会計上の判断や金額について、その理由を理解できる表示を行うこと。

以下は固定資産の帳簿価額を確認する場合の例である。

    $ owl explain balance PPE

    Property, plant and equipment
    JPY 800,000

    ├── Acquisition cost        1,000,000
    │   ├── Event: EVT-001
    │   ├── Decision: DEC-001
    │   └── Evidence: EVD-001
    │
    └── Accumulated depreciation -200,000
        ├── Decision: DEC-008
        ├── Method: Straight-line
        ├── Useful life: 5 years
        ├── Residual value: JPY 0
        └── Policy: IFRS-oriented-2027-v1

    Calculation:

      1,000,000 - 200,000 = 800,000 JPY

上記は、取得後に丸1年分の償却を行った仮定上の例である。

実際の償却額は、適用した会計方針と計算条件によって決定する。

## 17.6. 会計上の差分表示

帳簿の異なる状態を比較した場合に、会計上の意味を理解できる表示を行うこと。

    $ owl diff close/2027-01

    Accounting changes

      + 3 economic events
      + 2 accounting decisions
      + 4 journal entries
      + 2 clearing allocations
      ~ 1 decision superseded

    Financial impact

      Cash        2,400,000 -> 2,280,000    -120,000
      Payables      300,000 ->   220,000     -80,000
      Expenses      180,000 ->   220,000     +40,000

    Related changes

      JE-024  Settlement of AP-001
      JE-025  Office expenses
      DEC-008 Accounting estimate revised

    Integrity: VERIFIED

テキストファイルの変更内容のみを表示する機能とは区別する。

## 17.7. 訂正履歴の表示

訂正された会計情報について、訂正前後の内容と理由を確認できること。

    $ owl trace JE-014

    JE-014  Original entry
    │       Account: Office supplies
    │       Amount: JPY 120,000
    │
    ├── DEC-021  Original classification
    │
    ├── JE-031   Reversal entry
    │
    ├── DEC-042  Revised accounting decision
    │            Reason: Incorrect classification
    │
    └── JE-032   Corrected entry

    Current status: REVERSED

過去の仕訳が削除されたように見せず、その会計上の効果が取り消されていることを表現する。
