# OWL 課題管理表

基本設計書（[第 14 章 実装順序](../design/14-implementation-order.md)）の Phase ごとに、何が終わり何が残っているかをまとめる。設計書の各章と実装（`src/`・`crates/`・`test/`）を照らし合わせて判定する。

- 状態：**完了**（設計どおりに実装し、テストがある）・**一部**（一部だけ実装、または設計と違う形で仮に実装）・**未着手**
- 優先度は要件定義書の P0〜P3。Phase の番号と優先度は別物で、P0 はすべて Phase 2〜10 で完成させる。
- 確かめた時点：`cabal test` 1559 件・`cargo nextest` 96 件がすべて通る。`cabal build all` は警告がない。`just lint` は通る。

## 全体の状況

| Phase | 優先度 | 内容 | 状態 |
| --- | --- | --- | --- |
| 0 | — | 会計の中核 | 完了 |
| 1 | — | 文書の整備 | 完了（実装に合わせて更新を続ける） |
| 2 | P0 | 会計上の変更の管理 | 完了 |
| 3 | P0 | 証憑と法定保存のドメイン | 完了（拠点・取引先の View と画面は Phase 10） |
| 4 | P0 | Storage Provider・検索・税務調査向けの出力 | 未着手 |
| 5 | P0 | Canonical Store・バックアップと復元 | 完了 |
| 6 | P0 | 暗号・鍵・データ移行 | 完了（一部は Phase 8 の Membership に依存） |
| 7 | P0 | Rust の workspace・IPC・プロセスの監督・justfile・CI | 一部 |
| 8 | P0 | Exporter の確認・2 台の接続・Peer の認証・ペアリング・Membership | 一部 |
| 9 | P0 | 2 台の同期 | 一部（Gossip・再送・送信の待ち行列） |
| 10 | P0 | CLI の全コマンド・受入・性能・公開ドキュメント | 一部（TUI の一部のみ） |
| 11〜16 | P1 | 仕訳辞書・Full Mesh・探索エンジン・NAS/S3・スキャナ保存・インボイス・完全な税務調査向けの出力・管理会計 | 未着手 |
| 18 | P1 | 契約台帳・期限エンジン | 一部（ドメインと導出まで） |
| 19 | P1 | 制作資産・補助金、法人化・承継・関係当事者、源泉徴収・申告後の事象、エージェント主体・承継アクセス | 未着手（設計のみ。6.28〜6.31） |
| 20 | P2 | ロイヤリティの変動対価、決算期変更・廃業・清算、継続企業の評価記録 | 未着手（設計のみ。6.28、6.29） |
| 17 | P2 | 予算・費用配賦・資金繰り予測の高度なモデル | 未着手 |

## Phase 0：会計の中核（完了）

| ID | 項目 | 状態 | 実装 | 残り |
| --- | --- | --- | --- | --- |
| T0-01 | 共有カーネル（Money・Positive・Id・Reason・Validation・ContentHash・短縮 ID の解決） | 完了 | `Domain/Shared/*` | — |
| T0-02 | Book・Account・標準勘定科目・帳簿の準備状況 | 完了 | `Domain/Book*` | — |
| T0-03 | Period（会計年度・会計期間） | 完了 | `Domain/Period/FiscalYear` | — |
| T0-04 | Evidence（登録・紐付け・差替・取下げ・Waiver） | 完了 | `Domain/Evidence` | — |
| T0-05 | Ingestion & Matching | 完了 | `Domain/Ingestion` | — |
| T0-06 | Fact・Policy・Decision | 完了 | `Domain/{Fact,Policy,Decision}` | 利用者定義の判断規則・自動提案は P1（T14-04） |
| T0-07 | Ledger（下書き・転記・取消・PostingService） | 完了 | `Domain/Ledger/*` | — |
| T0-08 | Clearing・Reconciliation・Closing・Reporting | 完了 | `Domain/{Clearing,Reconciliation,Closing,Reporting}` | — |
| T0-09 | Asset（登録・評価・定額法の償却額の計算と償却仕訳の生成・見積りの改訂・売却と除却） | 完了 | `Domain/Asset` | — |
| T0-10 | 読み取りモデル `OpenItemView`・`JournalView` | 完了 | `Query/*` | 説明系は T10-04 |
| T0-11 | 平文の JSON Tx の保存・`linearize`・`mergeBranches` | 完了 | `Infrastructure/Store/Tx`・`Application/Command/Merge` | Canonical Store に置き換えた（T5-01〜T5-05） |
| T0-12 | アプリケーション層のユースケース（87） | 完了 | `Application/Command/*`・`Port/*` | — |

## Phase 2：会計上の変更の管理（完了）

| ID | 項目 | 状態 | 実装 | 残り |
| --- | --- | --- | --- | --- |
| T2-01 | 仕訳の訂正方式（取消・訂正・差額修正）と消込を含む取消（J10） | 完了 | `Domain/Correction`・`Decision` | — |
| T2-02 | 変更区分（C1〜C6） | 完了 | `Domain/Shared/Change`・`Decision` | — |
| T2-03 | 評価判断（誤謬・重要性） | 完了 | `Domain/Assessment` | — |
| T2-04 | 報告版の確定・承認・交付 | 完了 | `Domain/Reporting` | — |
| T2-05 | `KnownOn` と記録時点・認識時点の区別 | 完了 | `Query/History`・`CorrectionView`・`SubsequentEventView` | — |
| T2-06 | 修正した報告版（修正再表示・遡及適用・組替え）と期間別影響額（RS1〜RS3） | 完了 | `Domain/Decision`・`Domain/Reporting/Amendment`・`Command/Reporting/AmendReport`・`Query/ReportLineageView` | 画面（TUI）は T10 で |

## Phase 3：証憑と法定保存のドメイン（完了）

| ID | 項目 | 状態 | 実装 | 残り |
| --- | --- | --- | --- | --- |
| T3-01 | Evidence の拡張（6.3）：原本（子エンティティ・Artifact ID・取得経路・取得日時・取得者・取得元）、書類の種類（FR-EVD-001 の全種）、記載事項の抽出値と確認値（確認の履歴）、Waiver の理由（未入手・紛失） | 完了 | `Domain/Evidence`・`Application/Command/Evidence/ConfirmDocumentFields` | 異なるアルゴリズムのハッシュの比較の禁止（E8）は T5-01、複数の所在（AC-074）は T3-05 |
| T3-02 | Taxpayer：課税期間ごとの属性（申告の種類・青色申告・課税状態・インボイスの登録・会計期間・課税期間・規則の版）と `ConsumptionTaxMethod` の履歴（6.18） | 完了 | `Domain/Taxpayer`・`Taxpayer/{Profile,Method}` | 計算方式の適用可否は規則のデータで評価（2割・3割特例の境界は規則から読む）。AC-075・TP1〜TP5 |
| T3-03 | LegalRule（6.19）：規則の型（対象・施行日と適用期間・前提・値・例外・評価の版・出典・確認状態）、規則の検査、規則の組、評価の日による版の選択（`RuleGap`）、帳簿への採用の記録（`RuleSetAdopted`）、判定の根拠の表示（FR-RUL-006。専門家の確認を待つ状態は持たない）、法令上の例外の Waiver、同梱の規則のデータ（`rules/jp` の 19 規則、組の版 `jp-2026.12`。一次資料で 2026-12-09 に確認）とその読込 | 完了 | `Domain/LegalRule`・`Domain/LegalRule/Ref`・`Application/Command/LegalRule/AdoptRuleSet`・`Interface/Presenter/LegalRule/Review`・`Infrastructure/RuleData`・`rules/jp` | 3割特例の根拠条項の番号（国税庁の案内で確認、条番号は未確認）。法人の特定事項記載書類（2026-04-01 以後開始の事業年度）は書類の区分を足すときに登録 |
| T3-04 | Preservation：保存区分・保存義務・保存措置・運用の申告・評価（`NeedsReview`）・保存期間の計算・電子取引データの検索要件の免除と猶予の評価・削除を止める理由（6.20） | 完了 | `Domain/Preservation`・`Preservation/{Classification,Retention,Obligation,Measure,Practice,Compliance}` | 税務調査向けの出力（`RecordInspectionExport`）は T4。P-22・P-23・P-24 と法令の境界値のテストあり |
| T3-05 | Storage：保存先・所在・検証・可用性の観測・所在の削除（6.21） | 完了 | `Domain/Storage`・`Storage/{Provider,Location}` | ST1〜ST6・AC-072・AC-074。実際の読み書きは T4 |
| T3-06 | Tax の P0 部分：TaxAssessment 集約（6.16.1・6.16.4） | 完了 | `Domain/Tax` | 判定は規則の根拠か `RuleGap` を持ち、再評価は置き換えの記録。登録状況・仕入税額控除は P1（T14-02・T14-03） |
| T3-07 | 例外的な削除（redaction、9.15・DEC-022・DEC-031）のドメイン：原本の削除と保存義務の評価 | 完了 | `Domain/Redaction`・`Evidence` の `Redacted` | 値の抹消（`RedactionHash`・値のオブジェクト）と `owl redact` は Canonical Store（T5）の後 |
| T3-08 | 拠点（Office、6.23.1）：帳簿作成時の初回拠点、主たる拠点の切替・閉鎖（MS1・MS2）、CHK-MST-01 | 完了 | `Domain/Office`・`Application/Command/Master/{RegisterOffice,ChangeOffice,SetPrimaryOffice,CloseOffice}`・帳簿作成画面の拠点の入力欄 | `OfficeView`・`owl master office` は T10-06・T10-16 |
| T3-09 | 補助科目（6.1.3・6.23.3）：Account 集約の子エンティティ、指定必須、明細の補助科目の検証（MS5・J13）、`SubaccountBalanceView`（MS6） | 完了 | `Domain/Book/Account`・`Domain/Ledger/PostingService`・`Application/Command/Chart/{Add,Change,Deactivate,Reactivate}Subaccount`・`SetSubaccountRequirement`・`Query/SubaccountBalanceView`・`Domain/Book/Readiness`（CHK-MST-03） | — |
| T3-10 | 取引先（Counterparty、6.23.2）：登録・変更・無効化、登録番号の形式（MS7）、Fact・JournalLine・Evidence の取引先を自由文字列から `CounterpartyId` へ（保存形式の変更は初回リリース前） | 完了 | `Domain/Counterparty`・`Domain/{Fact,Evidence,Ledger/PostingService}`（参照の検証。取消・訂正は元の参照を引き継ぐ）・`Domain/Book/Readiness`（CHK-MST-02）・`Application/Command/Master/{Register,Change,Deactivate,Reactivate}Counterparty`・`Application/Command/Evidence/ChangeEvidenceCounterparty`。取引の一括記録は取引先を名称で受け取り、同じ名称の有効な取引先がなければ同じ Tx で登録する | `CounterpartyView` と TUI のマスタ画面は T10-06・T10-16。設計書 3.4 の `Domain/Master/` への移動（Office・Counterparty）は未実施 |

## Phase 4：Storage Provider・検索・税務調査向けの出力（未着手）

| ID | 項目 | 状態 | 実装 | 残り |
| --- | --- | --- | --- | --- |
| T4-01 | ローカルの Storage Provider（9.12） | 未着手 | — | 未対応の操作を成功として扱わない |
| T4-02 | 原本の取込と検証（ハッシュの照合・所在の確認日時） | 未着手 | — | 原本が取れないときに欠落を隠さない |
| T4-03 | 暗号化した検索用の索引（9.13） | 未着手 | — | Canonical Store から再構築できること |
| T4-04 | 電子取引データの検索（取引年月日・金額・取引先） | 未着手 | — | AC-078 |
| T4-05 | 最小限の税務調査向けの出力（原本と一覧・一致の確認） | 未着手 | — | AC-079 |

## Phase 5：Canonical Store・バックアップと復元（完了）

| ID | 項目 | 状態 | 実装 | 残り |
| --- | --- | --- | --- | --- |
| T5-01 | Envelope と保存オブジェクト・用途とアルゴリズム ID を持つハッシュの型（9.2） | 完了 | `Domain/Shared/Digest`（`Digest p`・`sha256/<用途>/1`）・`Store.Object` | — |
| T5-02 | Tx DAG（親 Tx の集合、9.3） | 完了 | `Codec`（Tx 本体の形式 2：親を Tx ID と `TxDigest` で参照）・`Store.Tx` | — |
| T5-03 | Manifest（9.4） | 完了 | `Store.Manifest`（端末ごと・seq・前の Manifest のハッシュ・末端・Tx の数）・巻き戻しの検出・`Engine.watchBook` の告知 | — |
| T5-04 | 原子的な書込（ロック・fsync・rename、9.5） | 完了 | `Store.Layout`（`withLock`・`writeDurably`）・`owl unlock`・9.5.3 の障害の注入 | — |
| T5-05 | 読込・検証・再生（9.6） | 完了 | `Store.Tx.loadBook`（照合の失敗は照会のみ・Equivocation の拒否）・`owl check`・右下の確認の表示 | 状態キャッシュ（9.13）は未実装（毎回すべて読む。性能の話で、正しさには影響しない） |
| T5-06 | 形式の版（9.7） | 完了 | `owl.toml` の `book.format`・Envelope・Tx 本体・Manifest・目録の版 | — |
| T5-07 | バックアップと復元（9.14） | 完了 | `Infrastructure/Backup`・`owl backup`・`owl backup verify`・`owl restore` | 目録のハッシュと末端は署名・暗号化した要約で照合する。差分・遠隔・世代管理・自動のバックアップは候補（未定） |

## Phase 6：暗号・鍵・データ移行（完了）

| ID | 項目 | 状態 | 実装 | 残り |
| --- | --- | --- | --- | --- |
| T6-01 | 正規化 JSON・Ed25519 の署名・XChaCha20-Poly1305 の暗号化（9.8） | 完了 | `Infrastructure.Crypto`（crypton）・`Crypto.Envelope`（RFC 8785 正規化・アルゴリズム ID・AAD に見出し）・Tx/Manifest/バックアップ要約の封印と読込時の検証。改ざん・鍵違い・差替えは拒否（P-20 テスト） | — |
| T6-02 | 鍵の保管・包装・更新・復旧コード | 完了 | `Crypto.KeyStore`（OS 資格情報ストア、fail-closed）・鍵包装（X25519+HKDF、往復テスト）・`owl init` の復旧コード表示と確認・復旧パッケージ（全 DEK/EEK 版、Argon2id）・`owl peer recover`・`owl peer rotate-keys`（新版で以後のオブジェクトを暗号化、古い版は保持、分岐中は拒否） | 新端末への `KeyEnvelope` 配布は Membership（Phase 8、T8-04/T8-05）と一緒に。状態キャッシュ（9.13）の暗号化は未実装 |
| T6-03 | データ移行（9.16、`owl migrate`） | 完了 | `Store.Migration`（`--dry-run`、移行前後の状態・件数・完全性の照合、一致したときだけ切替、移行元は `.migrated-v1/` に保全） | 旧形式の証憑原本（`evidence/sha256/`）がある帳簿は、Storage Provider（Phase 4）ができるまで中止する |

## Phase 7：Rust の workspace・IPC・プロセスの監督（一部）

| ID | 項目 | 状態 | 実装 | 残り |
| --- | --- | --- | --- | --- |
| T7-01 | Cargo workspace・`rust-toolchain.toml`・`Cargo.lock`・lint の設定 | 完了 | `crates/` | — |
| T7-02 | quiche の下限（0.29.3 以上）の検査 | 完了 | `crates/hushway/tests/supply_chain.rs` | CI で実行する（T7-07） |
| T7-03 | IPC（Protocol Buffers・版付き・16 MiB の上限・共通の検証例） | 完了 | `Ipc/{Wire,Message}`・`hushway::ipc`・`proto/owl/ipc/v1` | — |
| T7-04 | IPC の口：Windows の名前付きパイプ（所有者だけの ACL・最初のインスタンス・リモートの拒否・PID・トークンの定数時間の比較・1 接続） | 完了 | `Ipc/Pipe` | — |
| T7-05 | IPC の口：Unix Domain Socket | 未着手 | `PipeUnsupported` を返す | Linux・macOS で動かす |
| T7-06 | hushway の起動・監督・再起動の方針・停止の理由の表示（hushway が止まっても記帳が続く） | 完了 | `Infrastructure/Engine`・`app/Main.hs` | — |
| T7-07 | CI（quiche の下限・`cargo audit`・テスト・ベンチ） | 未着手 | — | 手元では `just ci`（lint・test・bench）で同じ検査をしている。CI ではベンチがすべて動くことを確かめる（GREEN との比較は手元の `just bench-compare`）。P0 の要件 ID のうちテスト名に現れないものを列挙する検査（13.9）と規則のデータの検査（13.10）も入れる。`.github/workflows/` はまだない |
| T7-08 | `owl serve`（同期の間だけ常駐） | 未着手 | — | 今は TUI を開いている間だけ hushway を監督する |
| T7-09 | justfile（`build`・`test`・`lint`・`run`・`bench`・`bench-save`・`bench-compare`・`ci`） | 完了 | `justfile`・`bench/` | — |

## Phase 8：Peer の認証・ペアリング・Membership（一部）

| ID | 項目 | 状態 | 実装 | 残り |
| --- | --- | --- | --- | --- |
| T8-01 | 阻止条件：quiche の公開 API で TLS Exporter の値を取り出せることの確認 | 完了 | `hushway::exporter`・`tests/exporter.rs`（quiche 0.30.1） | — |
| T8-02 | 2 台の QUIC 接続（Raw QUIC・ALPN `owl/1`・connection migration の無効化・使い捨ての TLS 鍵） | 完了 | `hushway::{node,tls}`、`EngineSpec` の 2 台の結合テスト | — |
| T8-03 | Peer の認証の手順（ストリーム 0 での証明の交換と判定の中継） | 一部 | `hushway::auth`・`Engine` の `Authenticator` | owl 側の署名と検証がまだなく、`unregistered` がすべて拒否する（鍵は T6-02 に依存） |
| T8-04 | ペアリング（9.10.3、`owl peer invite/join`） | 未着手 | — | — |
| T8-05 | Membership と失効・Membership Epoch（6.22） | 未着手 | — | AC-084 |

## Phase 9：2 台の同期（一部）

| ID | 項目 | 状態 | 実装 | 残り |
| --- | --- | --- | --- | --- |
| T9-01 | Gossip（告知・中継・本人の告知の優先・新しく認証された端末への送信） | 完了 | `hushway::gossip`・`Engine.watchBook` | — |
| T9-02 | 再送と送信の待ち行列 | 完了 | `hushway::{retry,outbox}` | — |
| T9-03 | Anti-Entropy（Manifest の照合と欠落の補完） | 未着手 | — | AC-088。Manifest（T5-03）に依存 |
| T9-04 | 転送・帯域制御 | 未着手 | — | — |
| T9-05 | Quarantine と検証・正本への昇格 | 未着手 | — | AC-087。失効後に作られた Tx の拒否 |
| T9-06 | 決定論的な統合 Tx・Attestation・Equivocation の拒否 | 一部 | `mergeBranches`（MG1〜MG3） | 9.3.3 の規則による ID、Attestation、Equivocation。AC-085 |
| T9-07 | 競合と解決 Tx（`owl sync conflicts/resolve`） | 未着手 | — | AC-086 |
| T9-08 | 原本の明示的な取得（`owl evidence fetch`） | 未着手 | — | AC-089 |
| T9-09 | mDNS による発見 | 未着手 | — | 今は `--dial` で相手を指定する |

## Phase 10：CLI・受入・性能・公開ドキュメント（一部）

| ID | 項目 | 状態 | 実装 | 残り |
| --- | --- | --- | --- | --- |
| T10-01 | TUI：帳簿の作成・取引の記録・仕訳の取消・仕訳の一覧 | 完了 | `Interface/*` | — |
| T10-02 | TUI：設定（言語・カラーテーマ・通信の表示の秒数）と日英の表示 | 完了 | `Interface/Preferences`・`Catalog/*` | — |
| T10-03 | TUI：右下の通信の表示と、画面の遷移を待つ間の処理中の表示 | 一部 | `Presenter/{Network/Pulse,Activity}`・`Tui.transit` | 処理中の表示の View と `transit` には自動テストがない |
| T10-04 | 説明系の読み取りモデル：trace・graph・explain（`*Explanation`）（6.13） | 未着手 | — | FR-TRC-*・FR-GRP-* |
| T10-05 | 参照・ラベル・log・意味的差分（6.14） | 一部 | `Query/History`（記録時点・認識時点） | `owl log`・`label`・`diff` |
| T10-06 | 11.2 のコマンド（`owl init`・`taxpayer`・`status`・`account`・`period`・`policy`・`opening`・`evidence`・`import`・`match`・`add`・`event`・`decide`・`review`・`journal`・`post`・`reverse`・`amend`・`assess`・`items`・`asset`・`clear`・`reconcile`・`show`・`find`・`log`・`label`・`trace`・`graph`・`explain`・`diff`・`check`・`close`・`report`・`export`・`compliance`・`storage`・`peer`・`sync`・`backup`・`restore`・`migrate`・`cache`・`redact`・`unlock`） | 未着手 | 起動の引数（`--offline`・`--network-demo`・`--listen`・`--dial`）だけ | ユースケースは揃っているので、入口と表示を足す |
| T10-07 | 出力の形式・エラー表示・終了コード（11.4〜11.6） | 一部 | 起動の引数の誤り（終了コード 2）。TUI の失敗の表示はコード・何が・なぜ・どう直すか（`Catalog/Failure/{Journal,Request}`：仕訳と入力の詰め替えの全規則） | 他のコンテキストの規則の文言（今は規則の名前を表示）。付録 D のコードの残り |
| T10-08 | 出力（`owl export`、CSV・JSON） | 未着手 | — | FR-EXP-* |
| T10-09 | 受入の筋書き（25.7）と AC-001〜AC-099 | 一部 | テストのある AC は [`test/Acceptance/Coverage.md`](../../test/Acceptance/Coverage.md) | 同表で「なし」の AC |
| T10-10 | 13.14 の 13 項目（25.13） | 未着手 | — | 初回リリースの判定 |
| T10-11 | 性質テスト P-01〜P-24（13 章） | 一部 | P-01・P-02・P-03・P-09・P-22・P-23・P-24 | P-17〜P-21（同期・暗号）ほか |
| T10-12 | 性能の測定（12.4） | 一部 | `bench/`（tasty-bench：実行時間と割り当て量。`just bench-save`・`just bench-compare`） | 12.4 の目標値との照合 |
| T10-13 | 公開ドキュメント（12.7） | 未着手 | `CHANGELOG.md` は雛形のまま | — |
| T10-14 | 処理時間の表示：全体の時間と件数（11.7.3、UX-020） | 未着手 | — | `Infrastructure/Timing.timed`（単調な時計・`evaluate . force`）、レスポンス DTO と読み取りモデルの `NFData`、完了の行 |
| T10-16 | TUI：マスタ画面（拠点・科目・取引先・仕訳辞書のタブ）、全画面共通の `m`、受理キーから生成する下部のキー案内（11.7、FR-MST-006） | 完了 | `Query/MasterView`（科目表・拠点・取引先の一覧）・`Interface/Controller/{Keys,Journal/JournalList,Master/MasterList}`・`Interface/Catalog/{Keys,Master/MasterList}`・`Interface/Presenter/Master/MasterList`・`Interface/View/Master/MasterList`（`Brick.Widgets.Table`）・`Tui`（全画面のキーを `Brick.Keybindings` で振り分け）。AC-097 | 仕訳辞書のタブは P1（FR-MST-005）まで空 |
| T10-17 | TUI：マスタの項目を受ける入力欄の候補と、`Ctrl+Space` で重ねて開くマスタ（11.7、FR-MST-007） | 完了 | `Query/MasterView`（`suggest*`）・`Interface/Controller/Master/Lookup`・`Interface/{Catalog,Presenter,View}/Master/Lookup`・`Interface/Forms`（`fieldLookup`）・`Tui`。AC-098 | 端末ごとの `Ctrl+Space` の届き方（`Ctrl+@` も受け付ける）は手元の端末で確かめる |
| T10-18 | TUI：マスタ画面からの拠点・科目・補助科目・取引先の登録・変更・使用の停止と再開（11.7、FR-MST-008） | 完了 | `Interface/{Controller,Catalog,Presenter}/{Master,Chart}/*`（ユースケースごと 18）・`Interface/Forms`（`masterForm`）・`Tui`。AC-099 | 仕訳辞書の編集は P1（FR-MST-005） |
| T10-15 | 処理時間の表示：内訳（読込・再生・保存・照会）（11.7.3） | 未着手 | — | 基盤層が段階ごとに `TimingSink` に書く。T10-14 の後 |

## Phase 11〜17：P1・P2（未着手）

| ID | Phase | 項目 | 状態 |
| --- | --- | --- | --- |
| T11-01 | 11 | 仕訳辞書（JournalTemplate、6.23.4。MS8） | 未着手 |
| T12-01 | 12 | 10 台規模の Full Mesh | 未着手 |
| T12-02 | 12 | 所在の共有と Discovery Lease（6.21.5） | 未着手 |
| T12-03 | 12 | hasskey の API の追加（呼出し側のチャレンジ・assertion の取出し・保存した assertion の再検証、6.25.10） | 完了（`authenticateChallenge`・`AssertionEvidence`・`verifyEvidence`・`es256KeyBytes`／`es256KeyFromBytes`） |
| T12-04 | 12 | 利用者と本人確認（ActorRegistry・`ActorClaim`・承認の検証・Quarantine の「承認」・`owl actor`、6.25） | 一部（Actor ドメインと承認の検証は実装済み。基盤は `Infrastructure.Passkey.organizationRPId` だけ。依存は Hackage の hasskey 1.1.0.0。登録・サインイン・承認の IO と `owl actor` は未実装） |
| T13-01 | 13 | Rust の探索エンジン | 未着手 |
| T13-02 | 13 | NAS（SMB・NFS）・S3 互換の Storage Provider | 未着手 |
| T14-01 | 14 | スキャナ保存の評価 | 未着手 |
| T14-02 | 14 | インボイス制度の登録状況 | 未着手 |
| T14-03 | 14 | 仕入税額控除と経過措置 | 未着手 |
| T14-04 | 14 | 判断規則と自動提案（6.7.5） | 未着手 |
| T14-05 | 14 | 特定電磁的記録（令和 7 年度改正）の税務上の効果：過少申告加算税の軽減の対象の判定と、青色申告特別控除（65 万円）の要件の評価。保存措置としての記録（`SpecifiedRecordSystem`）は T3-04 で済み | 未着手 |
| T15-01 | 15 | 完全な税務調査向けの出力（会計記録・判定・訂正の履歴・監査の証跡） | 未着手 |
| T15-02 | 15 | hledger 形式の出力 | 未着手 |
| T15-03 | 15 | 専門家に見せる資料（6.19.6、FR-RUL-007：青色申告決算書・消費税申告・法人の決算書と内訳明細書などに対応する数字と根拠。任意の出力で、どの操作の条件にもしない） | 未着手 |
| T16-01 | 16 | 明細の分類 `LineTags`（拠点・部門・分析軸）、勘定科目ごとの要否、割当の変更、`DimensionView`（6.24.1。MG1〜MG5） | 未着手 |
| T16-02 | 16 | 部門と部門階層の版（6.24.2。MG6〜MG8） | 未着手 |
| T16-03 | 16 | 定期取引と発生回の下書き（6.24.3。MG9・MG10） | 未着手 |
| T16-04 | 16 | 逆仕訳の予定と期首の取崩しの下書き（6.24.4。MG11〜MG13） | 未着手 |
| T16-05 | 16 | 確率的資金繰り予測：Kaplan–Meier・離散時間生存モデル・モンテカルロ法・初到達時刻・CFaR・バックテストと評価指標・`ForecastSpec`（6.24.7） | 未着手 |
| T16-06 | 16 | 仮想帳簿（6.24.8。MG16・MG17） | 未着手 |
| T17-01 | 17 | 予算と予実差異（6.24.5） | 未着手 |
| T17-02 | 17 | 費用配賦（6.24.6。MG14・MG15） | 未着手 |
| T17-03 | 17 | 多状態モデル・BSTS・階層ベイズ（6.24.7.3・6.24.7.5） | 未着手 |
| T18-01 | 18 | 契約台帳（Contract集約・イベント・Codec・Book統合、6.26） | 一部（ドメイン・イベント・状態・Codec・テストまで。TUI/CLI・Application層・証憑紐付けは残り） |
| T18-02 | 18 | 期限エンジン（Deadline導出・DeadlineView、6.27） | 一部（導出とクエリ・テストまで。規則データの同梱・休日繰り延べ・入口・完了記録は残り） |
| T19-01 | 19 | 制作プロジェクトと制作費の資産計上（ProductionProject・判断記録・Asset連携、6.28） | 未着手（設計のみ） |
| T19-02 | 19 | 補助金・助成金の記録と収益認識・圧縮記帳の判断（6.28） | 未着手（設計のみ） |
| T19-03 | 19 | 法人化・事業承継・事業譲渡の承継イベントと開始残高の系譜（6.29） | 未着手（設計のみ） |
| T19-04 | 19 | 関係当事者の登録・取引・私的利用の按分・集計（6.29） | 未着手（設計のみ） |
| T19-05 | 19 | 源泉徴収の記録・納付・消込と期限連携（6.30） | 未着手（設計のみ） |
| T19-06 | 19 | 申告の記録と訂正申告・更正・帳簿との差異の記録（6.30） | 未着手（設計のみ） |
| T19-07 | 19 | エージェント主体の登録・起票と承認の分担・失効（6.31） | 未着手（設計のみ） |
| T19-08 | 19 | 承継アクセスの方針と鍵の承継（6.31） | 未着手（設計のみ） |
| T20-01 | 20 | ロイヤリティの変動対価の見積り・制約・報告照合（6.28） | 未着手（設計のみ） |
| T20-02 | 20 | 決算期変更・短縮事業年度、廃業・清算（6.29） | 未着手（設計のみ） |
| T20-03 | 20 | 継続企業の前提の評価記録（6.29） | 未着手（設計のみ） |

## 次に取り組む順

依存の順に並べる。P0 を P1 より先に終える。

1. **Phase 5・6**（T5-01〜T5-07・T6-01〜T6-03）：Canonical Store と暗号。Manifest（T5-03）と鍵（T6-02）が、Phase 8・9 の残りの前提になる。
2. **Phase 4**（T4-01〜T4-05）：Storage Provider と検索。Phase 3 と Canonical Store に依存する。
3. **Phase 8・9 の残り**（T8-03〜T8-05・T9-03〜T9-09）、`owl serve`（T7-08）、Unix Domain Socket（T7-05）、CI（T7-07）。
4. **Phase 10**（T10-04〜T10-16。拠点・取引先の View と TUI のマスタ画面（T3-08・T3-10 の残り）を含む）：コマンドの入口・説明系・受入・性能・公開ドキュメント。ここで初回リリースを判定する。
