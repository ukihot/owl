# OWL 開発の約束事

ローカルファーストな会計システム「OWL」。会計の中核は Haskell、通信・ファイル探索・探索検索は Rust の内部コンポーネントで、中央 Hub を持たない P2P で動く。理念は "Accounting you can explain."（証憑から数字まで、理由が追える会計）。

## 1. 文書と優先順位

- 要件定義書：`docs/requirements/`。基本設計書：`docs/design/`。どちらも README.md が目次で、章・節は個別のファイルに分かれている。実装は基本設計書に従う。要件定義書と食い違う箇所を見つけたら、要件定義書を優先し、基本設計書を直す。
- 作業の段階（Phase）は基本設計書の第 14 章（`docs/design/14-implementation-order.md`）に従う。**文書の整備（Phase 1）のレビューが終わるまで、既存の会計ドメインに大規模な変更を加えない。**
- 要件の間で食い違いがある場合は、29 章の採用仕様を優先する。採用仕様を変えたら、関連する機能要件・適用範囲・優先度・受入基準を同時に更新し、食い違いを残さない（31.1）。
- 確定済みの優先度：
  - 固定資産管理（基本管理・定額法による償却額の自動計算と償却仕訳の生成・見積り履歴・売却・除却）は P0。自動償却は「計算と仕訳の生成」であり、利用者の確認なしの確定は行わない。
  - 会計判断の記録・方針管理・組込みの決定論的計算は P0、利用者定義の判断規則・自動提案・定型取引の自動判断は P1、汎用ルールエンジンと AI による会計判断は P3。
  - 次は P0（初回リリースに必須）：Canonical Store、Git に依存しない記録と復元、署名・暗号化・鍵管理、Tx DAG、証憑・法定保存のドメイン、納税者の課税期間ごとの属性、ローカルの Storage Provider、**電子取引データの法定保存要件の評価・保存期間の計算・最小限の税務調査向け出力・検索要件と免除条件の評価**、**課税期間ごとの消費税の計算方式の履歴**、法令の規則と出典の管理、2 台の LAN 同期、Membership と失効、Quarantine と Anti-Entropy、データ移行、バックアップと復元。スキャナ保存の評価と完全な税務調査向け出力は P1。
  - Phase の番号と優先度を混同しない。P0 の機能を、P1 の機能より後の Phase に残さない。
  - 納税者の属性（申告の種類・青色申告・消費税の課税状態・インボイスの登録状態・会計期間・課税期間・適用した規則の版）は課税期間ごとの履歴として持ち、現在の属性を過去の課税期間に当てはめない。消費税の計算方式は課税期間ごとに `ConsumptionTaxMethod`（`GeneralTaxation`・`SimplifiedTaxation`・`SpecialTwoTenths`・`SpecialThreeTenths`）で記録する。
- 法令の値（保存期間・経過措置の割合など）は、一次資料（国税庁・e-Gov 法令検索・財務省）で確かめ、出典と公表日を付けて規則として登録する。解説記事だけを根拠にしない。過去に一次資料で確認した値も、使う前に改正の有無を確かめる。
- 法令の規則は確認状態（`Draft`・`PrimarySourceChecked`）を持つ。これは規則のデータの確かさで、利用者の業務の手順ではない。規則による判定には規則の版・出典・一次資料の確認日を必ず表示し、専門家の保証や税務当局の認定のように表現しない。下書きの規則による判定は要確認とする。
- **専門家（税理士など）の確認を前提にしない。** 個人事業者が専門家なしで記帳から申告の準備まで進められることが前提である。専門家の確認を記録する状態や、専門家の確認が済むまで進めない手順を作らない。専門家に相談したいときのために、申告に関わる書類に対応する資料を任意で出力できるだけにする（FR-RUL-007、P1）。AI のレビューや開発者の判断を、専門家の確認として扱わない。

## 2. ツールチェーン（固定）

- Haskell：GHC 9.14.1 / cabal 3.18.2.0 / HLS 2.15.0.0（ghcup）。`cabal.project` の `with-compiler` と `index-state`、`cabal.project.freeze` で固定している。勝手に変えない。
- `default-language: GHC2024`、`OverloadedStrings`、`-Wall` ほか警告ゼロを保つ。
- テストは `cabal test`。テストの main（`test/Main.hs`）で標準出力を UTF-8 に固定している（Windows コンソールで日本語のテスト名が落ちるため）。
- Rust：`crates/` に Cargo workspace を置く（Peer の通信路 `crates/hushway`、探索・類似検索 `crates/shittaka`。どちらも非公開の内部クレートで `publish = false`）。Rust 1.100.1（`rust-toolchain.toml`）・edition 2024・`Cargo.lock` で固定し、勝手に変えない。lint は `crates/Cargo.toml` の `[workspace.lints]`（`unsafe_code` は forbid、clippy の all・pedantic・nursery・cargo を deny）。`cargo fmt --check` と `cargo clippy --all-targets -- -D warnings` を通す。テストは cargo-nextest で実行する（`crates/` で `cargo nextest run --locked`）。nextest は doctest を実行しないので、doctest を書いたら `cargo test --doc` も通す。hushway 単体は Haskell の Phase 3〜6 と並行して進め、IPC と `owl serve` の結合は Phase 7 で行う。
- quiche は **0.29.3 以上が必須**（CVE-2026-11941・12707・12523。0.29.2 以下は不可）。下限を Cargo.toml と CI で検査し、CI で `cargo audit` を実行して、既知の脆弱性があればリリースを止める。例外にするなら責任者・理由・期限・代替策を記録する。
- **使用する quiche（0.29.3 以上。現在は 0.30.1）の公開 API で TLS Exporter の値を取り出せることを、最初のプロトタイプで実コードによって確かめる**（阻止条件）。取り出せなければ、代わりの方式を勝手に作らず、Architecture Decision としてレビューに出す。内部 API への依存や unsafe なメモリ操作を足さない。
- Phase 7 以降のビルドとテストは justfile（`just build` / `just test` / `just lint`）にまとめ、cabal と cargo の両方を実行する。持ち出し・配布は `just dist` で owl・hushway・shittaka を同じ `dist/` へ集める（owl 単体では explore・同期の同伴実行ファイルが見つからない）。

## 3. アーキテクチャ

- プロセスの構成：

  ```
  owl（Haskell）               会計・税務・法定保存の判断、受信データの検証と正本への昇格、暗号鍵の管理
    ⇅ IPC（Protocol Buffers・版付き。Unix Domain Socket／Windows Named Pipe。ローカルユーザーに限定）
  hushway（Rust）   QUIC（quiche・ALPN owl/1）・mDNS・Gossip・Anti-Entropy・転送・帯域制御、ファイル探索
  shittaka（Rust）  探索・類似検索（Qdrant Edge）。最小限の検索用射影だけを受け取り、候補 ID・スコア・鮮度だけを返す
  ```

- 層と配置（Haskell）：

  ```
  src/
    Interface/          プレゼンテーション（CLI・Brick の TUI）
      Controller/       入力欄 → リクエスト DTO → ユースケース（業務規則を持たない）
      Presenter/        レスポンス DTO・読み取りモデル → 表示用の値
      View/             表示用の値 → Brick の部品
    Application/        Command の入口（純粋。IO を持たない）
      Command/          ハンドラ：受け取った状態でリクエストを解決 → ドメインの判断 → 確定する一連のイベントと新しい状態を返す
      Port/             リクエスト DTO（プレゼンテーションから）とレスポンス DTO（ドメインの結果から）への詰め替え
    Query/              Query の入口と読み取りモデル（アプリケーション層と同じ高さ）。検索・集計・複雑なフィルタもここ
    Domain/             Command 側の業務判断（純粋）。集約・decide・ドメインサービス
    Infrastructure/     IO（Canonical Store・暗号と鍵・Storage Provider・IPC・乱数・時計。Git に依存しない）
      Store/            保存データへのアクセス（DAO に相当）：Tx・Manifest・保存オブジェクトごとに 1 モジュール
      OpenBook          IO の外殻：帳簿の読込 → 純粋なユースケース → 確定した Tx の追記
  crates/               Rust の Cargo workspace（hushway：QUIC の専用通信路、shittaka：探索・類似検索）
  ```

- アプリケーション層は**ユースケースごとに 1 モジュール**とし、まとめファイル（`Handlers.hs`・`Request.hs` など）を作らない。ユースケースを足すときは `Port/<コンテキスト>/<ユースケース>.hs`（リクエスト・レスポンス DTO）と `Command/<コンテキスト>/<ユースケース>.hs`（ハンドラ）を 1 つずつ足し、テストも同じ単位で `test/Application/Command/<コンテキスト>/<ユースケース>Spec.hs` に置く。共通部分だけを `Command/{Env,Error,Run}`・`Port/Resolve/{Error,Value,Reference,Input}` に置く（`Input` は複数のユースケースが共有する入力：事実の内容・仕訳明細・会計判断）。
- プレゼンテーション層も**機能ごとに 1 モジュール**とし、1 ファイルにまとめない：`Controller/<コンテキスト>/<ユースケース>.hs`・`Presenter/<コンテキスト>/<ユースケース>.hs`・`View/<コンテキスト>/<画面>.hs`。共通部分だけを `Controller/Form`・`Presenter/{Notice,Failure}`・`View/{Name,Theme,Notice,Form}` に置き、テストも同じ単位で `test/Interface/...Spec.hs` に置く。
- **プレゼンテーション層（Controller・Presenter・View と Interface 直下の Forms・Maintenance・Tui）に文字列・文字のリテラルを書かない**（`Interface.LiteralSpec` で検査。CLI オプション名・環境変数名の構文リテラルだけ許容）。画面の文言の正本は `messages/<コンテキスト>/<機能>/{en,ja}.json` で、haraglide（DEC-040）が生成する型付きメッセージ関数を `Interface.Catalog.<コンテキスト>.<機能>` のラッパーから引く。訳し漏れ・余分なキー・パラメータ不一致は生成時のエラーになる（設計書 11.7.2）。言語決定は入口で一度だけ行う（保存済み設定＞`OWL_LANG`＞`LANG`＞`LC_ALL`＞英語。`Interface.Preferences.resolveLanguage`）。入力する語と入力欄は言語に依存させない（`Catalog.Token`・機能ごとの入力欄の型）。
- 利用者設定（言語・カラーテーマ・通信の表示の秒数）は端末ごとの値で、帳簿に記録せず同期もしない（`Interface.Preferences`）。読めなければ知らせてから既定値を使う。
- **shittaka との連携も基盤層の責務**：検索用射影の作成は Query 層の純粋関数、起動・監督・IPC・索引の暗号化は Infrastructure、表示は Interface。プレゼンテーション層は shittaka・IPC を import しない（要件定義 8.31、DEC-041）。
- **hushway との連携は基盤層の責務**：起動・監督・IPC は `Infrastructure.Engine`・`Infrastructure.Ipc.*` が担い、起動の組み立て（`app/Main.hs`）が画面に `NetworkFeed`（通信の出来事と停止の理由）として渡す。プレゼンテーション層は hushway・IPC を import しない。IPC の符号化は `.proto` からコードを生成せず、Rust（prost の derive）と Haskell（手書き）の両方を `proto/owl/ipc/v1/vectors.txt` の例で検証する。
- 応答に含める短縮 ID は、確定後の帳簿内で一意になる表示形式（`display*In`）で返す。
- Command も Query も入口（ハンドラ）は Domain の外にある。ただし **Command 側の業務判断はドメイン層だけが担う**。ハンドラは受け取った状態でリクエストを解決し、ドメインの判断を一つの Tx にまとめて返すだけで、業務規則も IO も持たない。
- **永続化は Functional Core, Imperative Shell で分ける。** Domain・Application・Query は永続化を知らず、状態を引数で受け取って結果を値で返す。リポジトリ・DAO にあたる型クラスや関数のレコードを内側の層に置かない（実装が一つのものに抽象を作らない。設計書 3.2）。読込と追記は外殻 `Infrastructure.OpenBook` が一度ずつ行い、保存データへのアクセスは `Infrastructure.Store.*` だけが行う。プレゼンテーション層が使ってよい Infrastructure は `OpenBook` だけで、`Store.*` を直接 import しない。実装が複数あるもの（Storage Provider のアダプタ）だけを関数のレコードにする。
- Domain は IO・例外・ファイル・ネットワーク・プロセス・時計・乱数・SQLite・Git を持たない。必要な値は引数で受け取る。Domain は Application・Query・Interface・Infrastructure を import しない。
- 正本は追記のみのドメインイベント列（Event Sourcing）。`decide :: … -> Command -> State -> Either [Error] [Event]` で検証し、`applyEvent` は検証せず状態に反映するだけ（全域関数）。
- 残高・未消込残高・会計グラフは保存せず導出する。
- ドメインイベント（`JournalPosted` などシステム内の状態変化）と、経済的事実（`BusinessEvent`：現実世界で起きた事実）は別の概念として扱う。

### 正本・同期・証憑・法令の原則

- **Git は正本ではない。** 会計上の正本は Canonical Store（署名付き・暗号化済みの保存オブジェクトと、署名付きの Manifest）。確定は Canonical Store への原子的な保存で成立する。**OWL は Git に依存せず、Git との連携機能（アダプタ）も持たない。** 履歴は Tx DAG、統合は `mergeBranches`、同期は P2P、バックアップは `owl backup` が担う。操作体験は Git に倣う（Git-inspired）が、Git と互換にはしない（Git-compatible ではない）。
- 因果関係は Tx DAG（親 Tx の集合）で表す。記録日時は順序の根拠にしない。
- **P2P は中核機能**で、中央 Hub・常時稼働ノードを前提にしない。会計上の競合がない分岐は、既存の `mergeBranches`（MG1〜MG3）を再利用して統合 Tx を自動で作る。統合 Tx は会計上の新しい判断を含めず、`owl log` と説明系の照会に必ず表示する。ID は正規化した親の集合と統合規則の版から決定論的に導き、主体・署名・到着時刻を混ぜない。同じ ID で内容が同じなら重複として 1 つにまとめ、内容が違えば不正（Equivocation）として拒否する。複数の Peer の署名は、内容とは別の Attestation として持つ。競合がある分岐は自動で確定しない。分岐中も通常の記帳は止めないが、締め・期間の再開・方針の変更・Membership の変更は、安全に確定できない限り拒否する。締めとの競合は、記録日時の比較ではなく Tx DAG・会計日・締めと転記のイベントから判断する。
- 受信データは Quarantine に置き、Haskell が検証を終えてから正本に昇格させる。受信しただけで正規のデータとして扱わない。Peer が失効した後に作った記録は受け入れない。判定は Tx を作った時点の Membership Epoch と失効イベントの照合で行い、失効前に正当に作られて遅れて届いた記録まで拒否しない。
- **ネットワークエンジンは Rust、会計の中核は Haskell。** Rust に会計・税務・法定保存の判断を実装しない。hushway に平文の会計データ・証憑と、データを復号できる鍵・Peer の身元を表す鍵を渡さない。例外は、通信路専用の使い捨ての TLS 鍵だけ（起動ごとにメモリ上で生成し、保存も再利用もしない）。shittaka については DEC-041 の範囲に限る例外として、Haskell が作る最小限の検索用射影だけを保護付きローカル IPC で渡す。鍵・正本・証憑の原本・所在は渡さず、平文をディスクとログに残さない。この例外を他の Rust コンポーネントに広げない。Peer の認証は、Haskell が TLS Exporter の値・双方の Peer ID・Organization ID・Repository ID・ALPN・Membership Epoch・プロトコルの版・接続上の役割に署名し、双方の Haskell が相手の署名を検証して行う。Exporter の値と秘密鍵は、ログに出さず、保存せず、Gossip で共有しない。接続の移行（connection migration）は無効にするが、これは脆弱性の修正の代わりではない。Rust のプロセスが止まっても記帳を続けられるようにする。
- **HTTP/3 は採用しない。** quiche を Raw QUIC（ALPN `owl/1`）で使う。HTTP の要求・応答を模倣する層を作らない。
- **証憑の原本は自動で複製しない。** 原本は Storage Provider に置き、利用者が明示的に要求したときだけ転送する。**証憑のメタデータは暗号化して P2P で同期する**（平文を Gossip に流さない）。
- **法定保存は標準機能。** 保存義務・実施した保存措置・ファイルの所在の確認を混同しない。保存先があること、ハッシュが一致すること、同期が終わったこと、過去に確認できたことだけでは、法令に適合したと判定しない。判断できない条件があれば `NeedsReview` とする。法令の規則は版付きの不変なデータとして持ち、if 文に固定値で埋め込まない。過去の判定を現在の規則で黙って再評価しない。
- 電子取引データは紙への出力だけで代わりにしない。検索要件の免除は、適用の経路（基準期間の売上高・整理した書面・ダウンロードの求めへの対応など）とその根拠を判定して記録する。OWL に出力機能があることだけでは免除が成立したとしない。ハッシュの一致や追記型のログだけで、真実性の要件を満たしたとしない（採用した改ざん防止の措置と業務の運用を合わせて評価する）。
- 保存期間は登録日からの固定年数で計算しない。起算日と期間は、書類の区分・申告の種類・課税期間・仕入税額控除との関係などから規則で決め、複数の保存義務があれば最も長いものを考慮する。期限を過ぎても自動で削除せず、削除の前に保存義務を評価し直す。
- 検索用 Index（法定検索の SQLite と、探索検索の shittaka）・状態キャッシュ・スナップショットは派生データとし、Canonical Store から再構築できるようにする。探索検索の結果とスコアを法定保存の評価に使わない。
- セキュリティ上重要な処理を、黙って弱い方式に切り替えない。署名の検証に失敗したら拒否し、暗号化に失敗したら保存しない。認証情報・秘密鍵を Tx・Manifest・Git・ログ・IPC・平文の設定ファイルに書かない。ログに平文の摘要・取引先・金額・証憑の本文を出さない。
- 設計上の優先順位は Security > Performance > Reliability > Convenience。ただし、セキュリティを理由に操作性を不必要に損なわない。性能を理由に、法定保存の要件・データの完全性・会計上の不変条件を緩めない。

### CQRS：説明可能性のための読み取りモデル

イベントソーシングは記録の手段であり、それだけでは説明可能にならない。**説明可能性は読み取りモデルで実現する。**

- **書き込み側（Command）**：集約・`decide`・ドメインサービス。不変条件を守ることだけに責任を持ち、`Either [Error] [Event]` を返す。問い合わせ用の機能（一覧・集計・説明）を集約に持たせない。不変条件の検証に必要な最小限の状態だけを持つ。
- **読み取り側（Query）**：同じイベント列から射影（projection）で構築するモデル。利用者の問い（「この数字はどこから来たか」「なぜこの残高か」「何によって決済されたか」「いつ・誰が・なぜ変えたか」「この証憑はどこにあり、保存義務を満たしているか」）に答える形で設計する。
- 読み取りモデルの結果は、答え（金額・状態）だけでなく**根拠**を必ず含む：構成要素と寄与額、由来となった記録の識別子、適用した規則・方針・計算過程（法令の規則なら版と確認状態）、取消・訂正された記録とその理由、記録した Tx。根拠を辿れない場合は不足として明示する。
- 過去の時点の問いに答えられるようにする（会計日軸と記録軸、設計書 6.14.3）。現在の関係を過去にもあったかのように見せない。過去の検証の成功を、現在アクセスできることとして見せない（検証した時刻を必ず示す）。
- 書き込み側は読み取りモデルに依存しない（検証に読み取りモデルを使わない）。読み取りモデルは書き込み側のイベントにだけ依存する。
- モジュール：書き込み側の判断は `Domain.<コンテキスト>`、その入口は `Application.Command.*`、読み取り側は `Query.*`。判断と射影は純粋関数でテストする。

## 4. DDD の責務配置

- **エンティティに振る舞いを持たせる**（モデル貧血を防ぐ）。自分の状態だけで判断できる規則・状態遷移・計算・自己検証はエンティティのメソッドにする。
- **単一エンティティが持つと不自然な機能、複数の集約にまたがる処理はドメインサービスへ委譲する**（例：`PostingService` は科目表・会計期間・他の仕訳を読む検証を持つ）。
- `decide` はコマンドをエンティティのメソッドとドメインサービスに振り分けるだけで、業務規則を持たない。
- アプリケーション層から使いやすい API にし、アプリケーション層に業務ロジックを染み出させない。
- **集約をまたぐ整合性規則はドメインサービスの純粋関数で判断する**（例：有効な消込がある仕訳の取消（J10）は、消込の取消と仕訳の取消を一つの判断として `decideCorrection` が決める）。内部では各集約の `decide` を再利用し、仮の状態を順に作って全体を検証し、すべて成功したときだけ全イベントを返す。
- 集約横断の規則を、別の経路（例：単独の `Reverse`）から迂回できないようにする。単独の操作でも同じ規則で拒否し、関連する記録まで取り消す操作は利用者が明示的に要求したときだけ行う。
- 集約横断の処理のために集約を統合しない。Saga・Process Manager・非同期イベントバスも使わない。P2P 同期でも、受信データの検証・昇格と統合 Tx の作成は、同期的な判断と原子的な保存で行う。
- 一つの操作から生じた複数のイベントは、共通の相関 ID（Tx・CorrelationId）で関連付け、訂正の経緯を追跡できるようにする。関連付けのためだけに新しい集約を作らない。
- **集約の境界を型で守る**：集約ルートと子エンティティの構成子は公開しない。子は集約ルートのメソッド経由でしか作成・変更・削除できず、各メソッドはまずルートの状態を確かめる。確定済みの記録を変更するコマンド・イベントは作らない（訂正は新しい記録で行う）。
- 会計（Accounting）・証憑（Evidence）・法定保存（Compliance）・税務（Tax）・保存先（Storage）・通信（Network）・暗号（Crypto）は初めから分ける。とくに Storage と Network を混同しない。それ以外は、必要になるまで抽象化しない。

## 5. エラー処理

| 分類 | 表現 | 処理 |
| --- | --- | --- |
| `DomainError`（業務上の失敗。法定保存・税務の判定の失敗を含む） | ADT ＋ `Either`／複数の違反は集めて返す（`Validation`） | 利用者に原因と修正方法を示す |
| `InfrastructureError`（環境の失敗。保存・Storage Provider・暗号・IPC・ネットワークの失敗を含み、種類ごとに構成子を分ける） | Infrastructure で IO 例外から変換した ADT | 帳簿を変えず中断し、復旧方法を示す。ネットワーク・Rust のプロセス・保存先の停止で記帳を止めない |
| 実行時例外（不具合） | `Control.Exception` | 最上位でだけ捕捉し安全に停止。非同期例外は握り潰さない |

ドメイン層で `error`・`throw`・`undefined`・部分関数を使わない。

## 6. 命名規則

### 型

| ドメイン概念 | 命名規則 | 例 |
| --- | --- | --- |
| Entity | 接尾辞なし | Account, FixedAsset |
| Aggregate Root | 接尾辞なし | JournalEntry, Ledger |
| Value Object | 接尾辞なし | Money, AccountingPeriod |
| Identifier | `*Id` | AccountId, EntryId |
| Enumeration | `*Type` / `*Kind` | AccountType, TransactionKind |
| State | `*State` | AssetState, LedgerState |
| Status | `*Status` | EntryStatus, PeriodStatus |
| Domain Event | 過去分詞 | EntryPosted, AssetAcquired |
| Domain Error | `*Error` | EntryError, DepreciationError |
| Domain Service | `*Service`（必要な場合のみ） | DepreciationService |
| Policy | `*Policy` | RecognitionPolicy |
| Rule | `*Rule` | RecognitionRule |
| Specification | `*Spec` | AccountSpec |
| Strategy / Method | `*Method` | DepreciationMethod |
| Calculation Result | `*Result` | DepreciationResult |
| Snapshot | `*Snapshot` | LedgerSnapshot |
| Read Model（読み取り側） | `*View` | OpenItemView, StatementView |
| 説明（根拠付きの回答） | `*Explanation` | BalanceExplanation, DecisionExplanation |
| 横断イベント | `DomainEvent` | 各コンテキストのイベントの和 |

### 関数

| 役割 | 命名規則 | 例 |
| --- | --- | --- |
| 生成・スマートコンストラクタ | `mk*` | mkMoney |
| 業務上の新規作成 | `create*` | createAccount |
| 業務上の状態遷移 | 業務動詞 | postEntry, closePeriod |
| 検証 | `validate*` | validateEntry |
| 状態判定 | `is*` | isBalanced |
| 可否判定 | `can*` | canPostEntry |
| 保有・包含判定 | `has*` | hasTransactions |
| 計算 | `calculate*` | calculateDepreciation |
| 導出 | `derive*` | deriveBalance |
| 変換 | `to*` / `from*` | toMinorUnits |
| 検索 | `find*` | findAccount |
| 規則の適用 | `apply*` | applyRecognitionRule |

ドメイン層では `update`・`process`・`handle`・`execute` のような抽象的な動詞を避ける。

### 永続化（Infrastructure だけ）

| 役割 | 命名規則 | 例 |
| --- | --- | --- |
| 保存データへのアクセス（DAO に相当。IO） | `Infrastructure.Store.<保存するもの>` | `Store.Tx`（今後 `Store.Manifest`・`Store.Object`） |
| その失敗 | `StoreError`（`InfrastructureError` の一種） | `Stale`・`Corrupt` |
| 読込（復号・検証まで含む） | `load*` | `loadBook`, `loadPeerId` |
| 正本への追記（上書き・削除しない） | `append*` | `appendTx` |
| 端末ごとのファイルの書込（上書き） | `save*` | `savePreferences` |
| 符号化・復号（純粋） | `encode*` / `decode*`（`Infrastructure.Codec`） | `encodeTx` |
| IO の外殻 | `Infrastructure.OpenBook`（`openBook`・`runUseCase`） | |

- `load*`・`append*`・`save*` は IO の関数だけに使う。Domain・Application・Query の `find*` は、受け取った状態の中の検索であり、永続化ではない。
- **`*Repository` を型・モジュールの名前に使わない。** OWL で Repository は同期の単位（帳簿）を指す（下の用語の対応）。保存データへのアクセスは `Store`、証憑の原本の保存先は `Storage`（Storage Provider）と呼び分け、`*Store` を保存先の名前に使わない。
- 端末ごとの利用者設定（`Interface.Preferences`）は帳簿の外のファイルで、プレゼンテーション層が `load*`・`save*` で直接読み書きする唯一の例外とする。

### 原則と補足

**命名規則はドメインの意味を明確にするためのものであり、ドメインモデルの構造を強制するものではない。**

- Entity・Aggregate Root・Value Object は、原則として業務上の自然な名称を使う（例：`Side` は識別子による同一性を必要とせず値そのものに意味があるので、`SideType` にしない）。
- `*State` は集合を表す接尾辞ではなく、状態遷移の対象となる状態表現（イベントの適用で構築される現在状態）に使う。
- 集約ルート（例：帳簿という業務概念の `Ledger`）と、その状態表現（`LedgerState`）・特定時点の保存（`LedgerSnapshot`）・イベント（`LedgerEvent`）は区別する。ただし状態表現が集約の状態を完全に表すなら、同じ実質の型を二重に定義しない。
- イベントの反映には `applyEvent` を使う（既に起きた事実の反映）。業務規則の適用には `applyRule` または `apply<規則名>` を使う（新たな判断の導出）。
- 命名規則への適合だけを目的とした型の分割・ラッピングは禁止する。
- 用語の対応：Repository（同期の単位）は既存の帳簿（`BookId`）を指す。コード上の名前は Book のまま変えない。Organization（鍵と Membership の単位）・Taxpayer（納税者）・Peer（端末）・Actor（利用者）は互いに別の概念として扱う。

## 7. 値と識別子の責務

- `Money` は正確な金額の保持と演算だけを担う（`Integer` の最小通貨単位）。途中計算は `Rational`、丸めは一度だけ行い、丸め前の値・結果・方式を記録する。最終期の端数調整や按分などの会計固有の処理は、減価償却・充当などのドメインが持つ。
- `Positive` は正の金額だけを表す（仕訳明細・消込金額）。`Money` 自体は正・零・負を許す。
- 識別子：`parseId`（正式な UUID 文字列の解析）／`generateId`（UUIDv7 の生成。バージョン・バリアントは生成側でテスト）／`displayId`（表示用の短縮 ID）／`resolveId`（短縮 ID を一意な正式 ID へ解決し、候補が複数あれば曖昧として拒否）。誤った仕訳や証憑を参照することは絶対に避ける。
- ハッシュは用途ごとに別の値として扱う（保存オブジェクトの完全性・証憑内容・通信フレーム）。各ハッシュにアルゴリズム ID と版を持たせ、異なるアルゴリズムのハッシュを直接比較しない。証憑内容は SHA-256 を継続する。
- 外部に公開する保存オブジェクトの ID には、内容のハッシュを使わない（不透明な識別子にする）。部分ハッシュは候補の絞り込みにだけ使い、同一性の確定には全体のハッシュを使う。ハッシュが一致しても、業務上の同一の書類とは断定しない。
- 証憑は Evidence ID で識別する。ファイル名・保存先のパスを識別子にしない。保存先が変わっても Evidence ID は変わらない。

## 8. TDD の進め方

1. **RED**：テストを先に書き、未実装（スタブ）の状態で**落ちることを必ず確認する**。テストランナーの異常終了などで件数が欠けていないかも確かめる。
2. **GREEN**：テストを通す最小の実装を書く。通ったら `just bench-save` で計測を保存する（`bench/green.csv`）。変えたコードを測るベンチが `bench/Main.hs` になければ、ここで足してから保存する。
3. **REFACTOR**：読みやすさの好みではなく、次の判定できる観点だけで直す。振る舞いを変えたら同じサイクル内で直す。
   - **現行の Haskell に沿う**（GHC 9.14・GHC2024）：古い書き方を残さない。例：`foldl` ではなく `foldl'`、`return`・`mapM_`・`sequence_` ではなく `pure`・`traverse_`・`sequenceA_`、`import qualified M` ではなく `import M qualified`、`deriving` は `stock`・`newtype`・`anyclass` を明示、`\x -> case x of` は `\case`、部分関数（`head`・`fromJust`・`!!`）は使わない。
   - **回り道・冗長な処理を削る**：同じ列の二度以上の走査、要らない中間リスト、件数とともに伸びるリストの線形探索（`Map`・`Set` を使う）、`nub` などの二乗の処理、`show` と `read` の往復、既存の関数の再実装。
   - **責務配置（§4）と命名（§6）**：規則に反していないかだけを見る。
   - 最後に一度だけ fourmolu（設定は `fourmolu.yaml`）で `src/`・`test/`・`bench/` を整形し、`cabal test` を通してから `just bench-compare` で GREEN と比べる。実行時間が 20% 以上遅いか、割り当て量が 5% 以上多いと失敗する。失敗したら原因を突き止め（どの処理が割り当てを増やしたか）、その原因も同じ観点で直して、比較が通るまで繰り返す。正しさのために避けられない悪化なら、理由を報告に書く。

正常系だけでなく、**異常系テストを大量に書く**。集約ルートを経由しない子エンティティの更新ができないことも検証する。

### リファクタリングの考え方

REFACTOR の観点は置き換え表ではない。例に載っていない構文にも、次の順に問いを当てて判断する（`Setup.hs` やスクリプトも対象）。

1. **構文より先に、構造が隠している欠陥を疑う。** 同じ条件を二か所で確かめていないか。条件の一部だけで候補を決め、後で失敗していないか。数・版・日付を文字列のまま比べていないか。処理を実行する環境と、処理の対象の環境を取り違えていないか。書き方を整えるだけでは、こうした欠陥は残る。
2. **手順ではなく、求めるものを書く。** 「順に調べ、だめなら次へ」という手続きは、「条件をすべて満たす候補のうち最良のもの」のような定義に直せないか考える。条件は一か所にまとめ、名前を付ける。手書きの再帰・入れ子の分岐・一度しか使わない真偽値の変数は、見直しの合図とする。
3. **意味は型と既存の抽象に持たせる。** 値は早めに意味のある型へ変換し、比較や選択はその型の性質に任せる。優先順位・失敗・繰り返しは、標準の型クラスと関数で表せないかを先に考える。
4. **新しさではなく、得られるものを採用の理由にする。** 言語拡張・抽象・依存は、誤りが減るか、意図が読み取りやすくなる場合だけ足す。同じ効果なら依存の少ない方を選ぶ。実験的な拡張は使わない。
5. **読む順と処理の順をそろえる。** 短く書くことを目的にしない。合成や演算子を追うのに立ち止まるなら、途中の値に名前を付けるか `do` に分ける。
6. **良い部分は残す。** 変える理由を言えない箇所は変えない。外部の制約でその形になっている箇所には、制約をコメントに残す。

レビューの指摘は、文面どおりに当てはめて終わりにしない。指摘の背後にある理由を取り出し、変更範囲のほかの箇所にも同じ問題がないかを確かめる。提案されたコードもコンパイルとテストで確かめ、採らないものは理由を報告する。

### テストの自己レビュー観点

- **空虚な成功を防ぐ**：性質テストは有効な入力と無効な入力を混ぜて生成し、`cover` / `checkCoverage` で受理・拒否それぞれの割合を保証する。
- **安全性と完全性の両方**：不正なものを拒否するだけでなく、正当なものを拒否しないことも検証する。
- **結果だけでなく経緯を検証する**：残高がゼロになるだけでなく、元の記録が保持され、関係（取消・訂正）と理由が残っていることを確かめる。空の集合に対する `all` で成功しないよう、存在も確認する。
- **性質を混ぜない**：結合則と交換則、正確性などを別々のテストにする。境界値・巨大値（`Int64` を超える金額など）は明示的なテストも足す。
- **部分関数・部分パターンを避ける**：`let Just`、`head`、`error` に頼るヘルパーを使わず、失敗理由が分かる形にする。
- **orphan instance を作らない**：`Arbitrary` を足す代わりに `forAll` を使う。
- **最初から通ったテストは変異テストで確かめる**：実装を意図的に壊し、テストが落ちることを確認してから元に戻す。
- **OS の違いで落ちない**：期待するパスは `</>` で組み立て、区切り文字を直接書かない。OS に依存する機能のテストは、OS の名前で分けずに `Support.Platform` で機能の有無を確かめ、ない環境では理由を示して保留にする。失敗を避けるためにテストを CI から外さない。
- **Git がなくても通る**：Git の有無に依存するテストを作らない。
- **法令の境界値**：施行日の前日・当日・経過措置の終了日などを明示的にテストし、新しい規則を足しても過去の判定が変わらないことを確かめる。
- **不確かなものを正常にしない**：未検証・未分類・オフライン・判断不能が `Compliant`・`Verified`・`Online` にならないことを確かめる。
- テスト名には要件 ID・不変条件 ID（例：`J1 FR-JNL-003`）を含める。

## 9. 作業上の注意

- Windows の Bash ツールの heredoc はバックスラッシュを 1 段減らす。Haskell のラムダ（`\x ->`）を含むコードを Python で書き換えるときは、スクリプトをファイルに書いてから実行する。
- 変異テストなどでソースを一時的に書き換えたら、中断された場合も含め、必ず元に戻ったことを確認する。
- コミットは指示があるまで行わない。
