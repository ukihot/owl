# OWL 課題管理表

基本設計書（[第 14 章 実装順序](../design/14-implementation-order.md)）の Phase ごとに、何が終わり何が残っているかをまとめる。設計書の各章と実装（`src/`・`crates/`・`test/`）を照らし合わせて判定する。

- 1 課題は 1 行だけに置き、所属 Phase は課題 ID の数字で決まる。他の Phase の作業はその課題の行に書かず、関連する課題 ID を「関連・備考」に書く。
- 状態は **完了**（設計どおりに実装し、テストがある）・**一部**（一部だけ実装、未検証を含む、または設計と違う形で仮に実装）・**未着手** のいずれかだけを使う。
- 「完了範囲」と「残り・未検証」を分ける。状態が完了なら「残り・未検証」は「—」、未着手なら「完了範囲」は「—」とする。
- 優先度は要件定義書の P0〜P3。Phase の番号と優先度は別物で、P0 はすべて Phase 10 までに完成させる。
- Phase 7 の確認（Windows、GHC 9.14.1）：`just lint`、`just test`（`cabal test` 1,790 件、`cargo nextest` 96 件）、`just test-without-git` が通る。Linux・macOS は CI で確かめる。

## 全体の状況

| Phase | 優先度 | 内容 | 状態 | 課題数（完了/一部/未着手） |
| --- | --- | --- | --- | --- |
| 0 | — | 会計の中核 | 完了 | 12（12/0/0） |
| 1 | — | 文書の整備 | 一部 | 1（0/1/0） |
| 2 | P0 | 会計上の変更の管理 | 完了 | 6（6/0/0） |
| 3 | P0 | 証憑と法定保存のドメイン | 一部 | 10（9/1/0） |
| 4 | P0 | Storage Provider・検索・税務調査向けの出力 | 完了 | 5（5/0/0） |
| 5 | P0 | Canonical Store・バックアップと復元 | 完了 | 7（7/0/0） |
| 6 | P0 | 暗号・鍵・データ移行 | 完了 | 3（3/0/0） |
| 7 | P0 | Rust の workspace・IPC・プロセスの監督・justfile・CI | 完了 | 9（9/0/0） |
| 8 | P0 | Peer の認証・ペアリング・Membership | 一部 | 5（4/1/0） |
| 9 | P0 | 2 台の同期 | 一部 | 9（7/2/0） |
| 10 | P0 | CLI・受入・性能・公開ドキュメント | 一部 | 18（4/10/4） |
| 11 | P1 | 仕訳辞書 | 一部 | 1（0/1/0） |
| 12 | P1 | Full Mesh・Discovery Lease・Actor/承認 | 一部 | 4（1/3/0） |
| 13 | P1 | 探索エンジン・NAS/S3 Storage Provider | 一部 | 2（0/2/0） |
| 14 | P1 | スキャナ保存・インボイス・仕入税額控除・判断規則・特定電磁的記録 | 一部 | 5（0/5/0） |
| 15 | P1 | 税務調査向けの出力・hledger 形式の出力・専門家に見せる資料 | 一部 | 3（0/3/0） |
| 16 | P1 | 管理会計 | 一部 | 6（0/6/0） |
| 17 | P2 | 予算・費用配賦・資金繰り予測の高度なモデル | 一部 | 3（0/3/0） |
| 18 | P1 | 契約台帳・期限エンジン | 一部 | 2（0/2/0） |
| 19 | P1 | 制作資産・補助金・法人化/承継・関係当事者・源泉徴収/申告・主体/承継アクセス | 未着手 | 8（0/0/8） |
| 20 | P2 | ロイヤリティの変動対価・決算期変更/廃業/清算・継続企業の評価記録 | 未着手 | 3（0/0/3） |
| 21 | P1 | 探索・類似検索 shittaka | 一部 | 6（4/1/1） |
| 22 | P2 | 制作台帳（リソース管理） | 一部 | 4（1/0/3） |

## Phase 0：会計の中核（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T0-01 | 共有カーネル（Money・Positive・Id・Reason・Validation・ContentHash・短縮 ID の解決） | 完了 | `Domain/Shared/*` | — | — |
| T0-02 | Book・Account・標準勘定科目・帳簿の準備状況 | 完了 | `Domain/Book*` | — | — |
| T0-03 | Period（会計年度・会計期間） | 完了 | `Domain/Period/FiscalYear` | — | — |
| T0-04 | Evidence（登録・紐付け・差替・取下げ・Waiver） | 完了 | `Domain/Evidence` | — | — |
| T0-05 | Ingestion & Matching | 完了 | `Domain/Ingestion` | — | — |
| T0-06 | Fact・Policy・Decision | 完了 | `Domain/{Fact,Policy,Decision}` | — | 利用者定義の判断規則・自動提案は P1（T14-04） |
| T0-07 | Ledger（下書き・転記・取消・PostingService） | 完了 | `Domain/Ledger/*` | — | — |
| T0-08 | Clearing・Reconciliation・Closing・Reporting | 完了 | `Domain/{Clearing,Reconciliation,Closing,Reporting}` | — | — |
| T0-09 | Asset（登録・評価・定額法の償却額の計算と償却仕訳の生成・見積りの改訂・売却と除却） | 完了 | `Domain/Asset` | — | — |
| T0-10 | 読み取りモデル `OpenItemView`・`JournalView` | 完了 | `Query/*` | — | 説明系は T10-04 |
| T0-11 | 平文の JSON Tx の保存・`linearize`・`mergeBranches` | 完了 | `Infrastructure/Store/Tx`・`Application/Command/Merge` | — | Canonical Store に置き換えた（T5-01〜T5-05） |
| T0-12 | アプリケーション層のユースケース（87） | 完了 | `Application/Command/*`・`Port/*` | — | — |

## Phase 1：文書の整備（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T1-01 | 文書の整備（要件定義書・基本設計書・CLAUDE.md） | 一部 | 要件定義書・基本設計書・CLAUDE.md の整備 | 実装に合わせた更新の継続 | — |

## Phase 2：会計上の変更の管理（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T2-01 | 仕訳の訂正方式（取消・訂正・差額修正）と消込を含む取消（J10） | 完了 | `Domain/Correction`・`Decision` | — | — |
| T2-02 | 変更区分（C1〜C6） | 完了 | `Domain/Shared/Change`・`Decision` | — | — |
| T2-03 | 評価判断（誤謬・重要性） | 完了 | `Domain/Assessment` | — | — |
| T2-04 | 報告版の確定・承認・交付 | 完了 | `Domain/Reporting` | — | — |
| T2-05 | `KnownOn` と記録時点・認識時点の区別 | 完了 | `Query/History`・`CorrectionView`・`SubsequentEventView` | — | — |
| T2-06 | 修正した報告版（修正再表示・遡及適用・組替え）と期間別影響額（RS1〜RS3） | 完了 | `Domain/Decision`・`Domain/Reporting/Amendment`・`Command/Reporting/AmendReport`・`Query/ReportLineageView` | — | 画面（TUI）は T10 で |

## Phase 3：証憑と法定保存のドメイン（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T3-01 | Evidence の拡張（6.3）：原本（子エンティティ・Artifact ID・取得経路・取得日時・取得者・取得元）、書類の種類（FR-EVD-001 の全種）、記載事項の抽出値と確認値（確認の履歴）、Waiver の理由（未入手・紛失） | 完了 | `Domain/Evidence`・`Application/Command/Evidence/ConfirmDocumentFields` | — | 異なるアルゴリズムのハッシュの比較の禁止（E8）は T5-01、複数の所在（AC-074）は T3-05 |
| T3-02 | Taxpayer：課税期間ごとの属性（申告の種類・青色申告・課税状態・インボイスの登録・会計期間・課税期間・規則の版）と `ConsumptionTaxMethod` の履歴（6.18） | 完了 | `Domain/Taxpayer`・`Taxpayer/{Profile,Method}` | — | 計算方式の適用可否は規則のデータで評価（2割・3割特例の境界は規則から読む）。AC-075・TP1〜TP5 |
| T3-03 | LegalRule（6.19）：規則の型（対象・施行日と適用期間・前提・値・例外・評価の版・出典・確認状態）、規則の検査、規則の組、評価の日による版の選択（`RuleGap`）、帳簿への採用の記録（`RuleSetAdopted`）、判定の根拠の表示（FR-RUL-006。専門家の確認を待つ状態は持たない）、法令上の例外の Waiver、同梱の規則のデータ（`rules/jp` の 19 規則、組の版 `jp-2026.12`。一次資料で確認、3割特例は平成28年改正法附則第51条の3）とその読込 | 一部 | `Domain/LegalRule`・`Domain/LegalRule/Ref`・`Application/Command/LegalRule/AdoptRuleSet`・`Interface/Presenter/LegalRule/Review`・`Infrastructure/RuleData`・`rules/jp` | 法人の特定事項記載書類（2026-04-01 以後開始の事業年度）は書類の区分を足すときに登録 | — |
| T3-04 | Preservation：保存区分・保存義務・保存措置・運用の申告・評価（`NeedsReview`）・保存期間の計算・電子取引データの検索要件の免除と猶予の評価・削除を止める理由（6.20） | 完了 | `Domain/Preservation`・`Preservation/{Classification,Retention,Obligation,Measure,Practice,Compliance}` | — | 税務調査向けの出力（`RecordInspectionExport`）は T4。P-22・P-23・P-24 と法令の境界値のテストあり |
| T3-05 | Storage：保存先・所在・検証・可用性の観測・所在の削除（6.21） | 完了 | `Domain/Storage`・`Storage/{Provider,Location}` | — | ST1〜ST6・AC-072・AC-074。実際の読み書きは T4 |
| T3-06 | Tax の P0 部分：TaxAssessment 集約（6.16.1・6.16.4） | 完了 | `Domain/Tax` | — | 判定は規則の根拠か `RuleGap` を持ち、再評価は置き換えの記録。登録状況・仕入税額控除は P1（T14-02・T14-03） |
| T3-07 | 例外的な削除（redaction、9.15・DEC-022・DEC-031）のドメイン：原本の削除と保存義務の評価 | 完了 | `Domain/Redaction`・`Evidence` の `Redacted` | — | 値の抹消（`RedactionHash`・値のオブジェクト）と `owl redact` は Canonical Store（T5）の後 |
| T3-08 | 拠点（Office、6.23.1）：帳簿作成時の初回拠点、主たる拠点の切替・閉鎖（MS1・MS2）、CHK-MST-01 | 完了 | `Domain/Master/Office`・`Application/Command/Master/{RegisterOffice,ChangeOffice,SetPrimaryOffice,CloseOffice}`・帳簿作成画面の拠点の入力欄 | — | `OfficeView`・`owl master office` は T10-06・T10-16 |
| T3-09 | 補助科目（6.1.3・6.23.3）：Account 集約の子エンティティ、指定必須、明細の補助科目の検証（MS5・J13）、`SubaccountBalanceView`（MS6） | 完了 | `Domain/Book/Account`・`Domain/Ledger/PostingService`・`Application/Command/Chart/{Add,Change,Deactivate,Reactivate}Subaccount`・`SetSubaccountRequirement`・`Query/SubaccountBalanceView`・`Domain/Book/Readiness`（CHK-MST-03） | — | — |
| T3-10 | 取引先（Counterparty、6.23.2）：登録・変更・無効化、登録番号の形式（MS7）、Fact・JournalLine・Evidence の取引先を自由文字列から `CounterpartyId` へ | 完了 | `Domain/Master/Counterparty`（Office とともに `Domain/Master/` へ移動）・`Domain/{Fact,Evidence,Ledger/PostingService}`（参照の検証）・`Domain/Book/Readiness`（CHK-MST-02）・`Application/Command/Master/{Register,Change,Deactivate,Reactivate}Counterparty`・`Query/MasterView.counterpartyView` と TUI マスタ画面（T10-16） | — | — |

## Phase 4：Storage Provider・検索・税務調査向けの出力（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T4-01 | ローカルの Storage Provider（9.12） | 完了 | `Infrastructure.Storage.Local`、`owl storage add`（`local`・`external`）と `owl storage list`。保存先の識別、操作の可否、未対応時の拒否（ST2） | — | NAS・S3 は P1 |
| T4-02 | 原本の取込と検証 | 完了 | `owl evidence add --electronic`・`storage verify`。原本のディスクへの同期・再読込、暗号化した所在、存在・読取・ハッシュと観測日時。未参照原本の検出と再利用（CHK-STG-03） | — | [操作例と原本の扱い](../design/09-persistence/12-storage-provider.md#9124-ローカルでの操作例)。統合テストは `test/Infrastructure/OriginalsSpec.hs` |
| T4-03 | 暗号化した検索用の索引（9.13） | 完了 | `Infrastructure.Store.SearchIndex`。メモリ上の SQLite 全体を認証付き暗号化。末端の照合・差分更新、破損時の再構築、`owl cache rebuild` | — | — |
| T4-04 | 電子取引データの検索 | 完了 | `Query.EvidenceSearch`・`owl evidence search`。確認済みの取引年月日・金額の範囲と取引先の複合条件、運用の申告・記録済みの評価と根拠の表示（AC-078） | — | — |
| T4-05 | 最小限の税務調査向けの出力 | 完了 | `Query.Compliance.InspectionExport`・`owl compliance export`。期間指定、出力前確認、原本・CSV・書面用一覧、再読込照合、失敗理由、`InspectionExported` と照合成功時の保存措置（AC-079） | — | 完全な出力は P1 |

## Phase 5：Canonical Store・バックアップと復元（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T5-01 | Envelope と保存オブジェクト・用途とアルゴリズム ID を持つハッシュの型（9.2） | 完了 | `Domain/Shared/Digest`（`Digest p`・`sha256/<用途>/1`）・`Store.Object` | — | — |
| T5-02 | Tx DAG（親 Tx の集合、9.3） | 完了 | `Codec`（Tx 本体の形式 2：親を Tx ID と `TxDigest` で参照）・`Store.Tx` | — | — |
| T5-03 | Manifest（9.4） | 完了 | `Store.Manifest`（端末ごと・seq・前の Manifest のハッシュ・末端・Tx の数）・巻き戻しの検出・`Engine.watchBook` の告知 | — | — |
| T5-04 | 原子的な書込（ロック・fsync・rename、9.5） | 完了 | `Store.Layout`（`withLock`・`writeDurably`）・`owl unlock`・9.5.3 の障害の注入 | — | — |
| T5-05 | 読込・検証・再生（9.6） | 完了 | `Store.Tx.loadBook`（照合の失敗は照会のみ・Equivocation の拒否）・状態キャッシュ（9.13.1、`Store.StateCache`：DEK で暗号化、接頭辞一致で差分再生、`owl check` は全件再生）・右下の確認の表示 | — | — |
| T5-06 | 形式の版（9.7） | 完了 | `owl.toml` の `book.format`・Envelope・Tx 本体・Manifest・目録の版 | — | — |
| T5-07 | バックアップと復元（9.14） | 完了 | `Infrastructure/Backup`・`owl backup`・`owl backup verify`・`owl restore` | — | 目録のハッシュと末端は署名・暗号化した要約で照合する。差分・遠隔・世代管理・自動のバックアップは候補（未定） |

## Phase 6：暗号・鍵・データ移行（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T6-01 | 正規化 JSON・Ed25519 の署名・XChaCha20-Poly1305 の暗号化（9.8） | 完了 | `Infrastructure.Crypto`（crypton）・`Crypto.Envelope`（RFC 8785 正規化・アルゴリズム ID・AAD に見出し）・Tx/Manifest/バックアップ要約の封印と読込時の検証。改ざん・鍵違い・差替えは拒否（P-20 テスト） | — | — |
| T6-02 | 鍵の保管・包装・更新・復旧コード | 完了 | `Crypto.KeyStore`（OS 資格情報ストア、fail-closed）・鍵包装（X25519+HKDF、往復テスト）・`owl init` の復旧コード表示と確認・復旧パッケージ（全 DEK/EEK 版、Argon2id）・`owl peer recover`・`owl peer rotate-keys`（新版で以後のオブジェクトを暗号化、古い版は保持、分岐中は拒否） | — | — |
| T6-03 | データ移行（9.16、`owl migrate`） | 完了 | `Store.Migration`（`--dry-run`、移行前後の状態・件数・完全性の照合、一致したときだけ切替、移行元は `.migrated-v1/` に保全） | — | 旧形式の原本（`evidence/sha256/`）の移行は対象外。該当時は変更せず中止する |

## Phase 7：Rust の workspace・IPC・プロセスの監督・justfile・CI（完了）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T7-01 | Cargo workspace・`rust-toolchain.toml`・`Cargo.lock`・lint の設定 | 完了 | `crates/` | — | — |
| T7-02 | quiche の下限（0.29.3 以上）の検査 | 完了 | `crates/hushway/tests/supply_chain.rs`（CI で実行） | — | — |
| T7-03 | IPC（Protocol Buffers・版付き・16 MiB の上限・共通の検証例） | 完了 | `Ipc/{Wire,Message}`・`hushway::ipc`・`proto/owl/ipc/v1` | — | — |
| T7-04 | IPC の口：Windows の名前付きパイプ（所有者だけの ACL・最初のインスタンス・リモートの拒否・PID・トークンの定数時間の比較・1 接続） | 完了 | `Ipc/Pipe` | — | — |
| T7-05 | IPC の口：Unix Domain Socket（権限 0700 の使い捨てのフォルダ・先取りの拒否・PID・1 接続） | 完了 | `Ipc/Pipe`（読み書きは Windows と共通）。Linux・macOS の CI で確認 | — | — |
| T7-06 | hushway の起動・監督・再起動の方針・停止の理由の表示（hushway が止まっても記帳が続く） | 完了 | `Infrastructure/Engine`・`app/Main.hs` | — | — |
| T7-07 | CI（quiche の下限・`cargo audit`・Haskell の依存の勧告・要件 ID の一覧・テスト・Git のないテスト・ベンチ） | 完了 | `.github/workflows/ci.yml`・`.github/actions/setup`・`ci/`・`justfile`。lint、hasskey（Windows・Linux）、owl（Windows・Linux・macOS）が CI で成功 | — | — |
| T7-08 | `owl serve`（同期の間だけ常駐）・`owl sync start / stop / status` | 完了 | `Infrastructure/Sync/{Control,Serve}`・`Query/SyncView`・`Interface/{Controller,Presenter}/Sync/Service` | — | 最終同期日時と、未同期・隔離中の件数は転送（Phase 9）で加える |
| T7-09 | justfile（`build`・`test`・`test-without-git`・`lint`・`run`・`bench`・`bench-save`・`bench-compare`・`ci`） | 完了 | `justfile`・`bench/` | — | — |

## Phase 8：Peer の認証・ペアリング・Membership（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T8-01 | 阻止条件：quiche の公開 API で TLS Exporter の値を取り出せることの確認 | 完了 | `hushway::exporter`・`tests/exporter.rs`（quiche 0.30.1） | — | — |
| T8-02 | 2 台の QUIC 接続（Raw QUIC・ALPN `owl/1`・connection migration の無効化・使い捨ての TLS 鍵） | 完了 | `hushway::{node,tls}`、`EngineSpec` の 2 台の結合テスト | — | — |
| T8-03 | Peer の認証の手順（ストリーム 0 での証明の交換と判定の中継） | 完了 | `hushway::auth`・`Engine` の `Authenticator`・`Infrastructure.Membership`（署名と検証、Membership に基づく判定。未知の Epoch・失効後・組織や帳簿の不一致は拒否） | — | 相手の Epoch が新しい場合の同期してからの再試行は Phase 9 |
| T8-04 | ペアリング（9.10.3、`owl peer invite/join`） | 一部 | `owl peer invite/join/list/show/role/revoke`・招待コードと HMAC・招待コードの QR 表示（`Infrastructure.QrCode`）・指紋の承認・`KeyEnvelope` の配布（全 DEK/EEK 版）・認証後のペイロード（hushway は中身を解釈しない） | 参加には帳簿の複製が要る（正本の転送は Phase 9） | — |
| T8-05 | Membership と失効・Membership Epoch（6.22） | 完了 | `Domain.Membership`・Epoch の Tx/Manifest への組込み・失効と鍵の更新・復旧（Root 鍵の署名で全端末を失効）・読込時の作成者検証 | — | AC-084。失効後に作られた受信 Tx の拒否は Quarantine（Phase 9） |

## Phase 9：2 台の同期（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T9-01 | Gossip（告知・中継・本人の告知の優先・新しく認証された端末への送信） | 完了 | `hushway::gossip`・`Engine.watchBook` | — | — |
| T9-02 | 再送と送信の待ち行列 | 完了 | `hushway::{retry,outbox}` | — | — |
| T9-03 | Anti-Entropy（Manifest の照合と欠落の補完） | 一部 | `hushway::sync`（範囲ハッシュ・Want）・`Infrastructure.Sync.Store`・IPC 在庫/オブジェクト/Manifest 要求。接続時・5 分周期・告知契機・`SyncNow` | 実 LAN・実 QUIC は VM の UDP 制約で未検証。AC-088 | — |
| T9-04 | 転送・帯域制御 | 完了 | 同期/原本ストリーム分離、urgency 優先度、トークンバケット（同期 8 MiB/s・原本 1 MiB/s・同時原本 2）、構成員・利用者構成の変更 Tx の優先クラス（owl が IPC で伝え、hushway の送信待ちで先頭側に入れる。鍵の更新は Tx に現れないため対象外）、flush 時のペーシング（quiche の送信時刻を待つ） | — | — |
| T9-05 | Quarantine と検証・正本への昇格 | 完了 | `Infrastructure.Sync.Store`（形式・帳簿・復号・正規化・署名・Membership/Epoch・権限・DAG・ドメイン、親待ち再検証、`owl sync quarantine [--discard]`） | — | 承認検証は T12-04 で実装。AC-087 |
| T9-06 | 決定論的な統合 Tx・Attestation・Equivocation の拒否 | 完了 | `Application.Command.Merge`（親 ID 順・UUIDv8・無署名内容の再計算検証）、Attestation オブジェクト、同一 Tx ID 異 digest・同一オブジェクト ID 異内容の証拠保全 | — | AC-085 |
| T9-07 | 競合と解決 Tx（`owl sync conflicts/resolve`） | 完了 | `conflictReport`（試算表の差を含む）・`resolveBranches`（除外 Tx と理由を記録、履歴に残す）・CLI | — | AC-086 |
| T9-08 | 原本の明示的な取得（`owl evidence fetch`） | 完了 | `Infrastructure.Sync.Fetch`・転送鍵（EEK 包装）・ChunkHash・ContentHash 照合・所在/検証の同一 Tx 記録。ハッシュ不一致時は保存せず所在と `EvidenceVerified (Failed HashMismatch)` を記録 | — | AC-089 |
| T9-09 | mDNS による発見 | 一部 | `hushway::mdns`（`_owl._udp`、A/AAAA、ff02::fb と 224.0.0.251、TXT は不透明な組織値のみ、認証まで同期しない） | 実 LAN 未検証（IPv4・IPv6 の両方で広告・発見する） | — |

## Phase 10：CLI・受入・性能・公開ドキュメント（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T10-01 | TUI：帳簿の作成・取引の記録・仕訳の取消・仕訳の一覧 | 完了 | `Interface/*` | — | — |
| T10-02 | TUI：設定（言語・カラーテーマ・通信の表示の秒数）と日英の表示 | 完了 | `Interface/Preferences`・`Catalog/*` | — | — |
| T10-03 | TUI：右下の通信の表示と、画面の遷移を待つ間の処理中の表示 | 一部 | `Presenter/{Network/Pulse,Activity}`・`Tui.transit` | 処理中の表示の View と `transit` には自動テストがない | — |
| T10-04 | 説明系の読み取りモデル：trace・graph・explain（`*Explanation`）（6.13） | 一部 | `Query/Traceability`（Tx 履歴から関係を導出し、記録 Tx・終了 Tx・取消訂正の理由・不足を刻む射影、方向・深さ・関係/種類/期間フィルタ・上限・過去時点の探索、由来経路、参照完全性・循環の検出）・`Query/Explanation`（残高・判断・表示行・未消込明細・任意記録の説明）・`owl trace`・`owl graph`・`owl explain` の最小入口（`Interface/{Controller,Presenter,Catalog}/Traceability/Explain`、`messages/traceability/explain/`） | `owl graph` の `--relations`・`--kinds`・`--period` の CLI オプション、TUI の説明画面、射影の性能（300 取引で約 380 ms。Tx ごとの全状態再導出をやめる最適化）は T10-06・T10-12。受入 AC-029・AC-030 の通し確認は T10-09 | 読み取りモデルと最小の CLI 入口 |
| T10-05 | 参照・ラベル・log・意味的差分（6.14） | 一部 | `Query/History`（記録時点・認識時点） | `owl log`・`label`・`diff` | — |
| T10-06 | 11.2 のコマンド（`owl init`・`taxpayer`・`status`・`account`・`period`・`policy`・`opening`・`evidence`・`import`・`match`・`add`・`event`・`decide`・`review`・`journal`・`post`・`reverse`・`amend`・`assess`・`items`・`asset`・`clear`・`reconcile`・`show`・`find`・`log`・`label`・`trace`・`graph`・`explain`・`diff`・`check`・`close`・`report`・`export`・`compliance`・`storage`・`peer`・`sync`・`backup`・`restore`・`migrate`・`cache`・`redact`・`unlock`） | 一部 | 起動引数・帳簿の保守・`serve`・`sync start / stop / status`・電子取引の原本取込、検索、保存先、検証、調査向け出力、索引再構築 | 残りのコマンドの入口と表示を足す | — |
| T10-07 | 出力の形式・エラー表示・終了コード（11.4〜11.6） | 一部 | 起動の引数の誤り（終了コード 2）。TUI の失敗の表示はコード・何が・なぜ・どう直すか（`Catalog/Failure/{Journal,Request}`：仕訳と入力の詰め替えの全規則） | 他のコンテキストの規則の文言（今は規則の名前を表示）。付録 D のコードの残り | — |
| T10-08 | 出力（`owl export`、CSV・JSON） | 一部 | `Query/Export`（仕訳明細・確定報告の表示行・追跡ノード/関係・全体（仕訳・マスタ・報告・証憑メタデータ・関係）の構造化モデル、期間/科目（子孫）/取引先フィルタ、欠落の列挙）・`Infrastructure/ExportFile`（UTF-8・LF、CSV 引用と数式注入防止、JSON 整形、金額は最小単位の文字列、上書き・帳簿内書込の拒否）・`owl export journal\|report [REPORT]\|trace [ID]\|all`（`--format`・`--out` 省略時は標準出力・`--period`/`--from`/`--to`/`--at`/`--account`/`--counterparty`、平文と欠落を標準エラーと先頭コメントに明示） | TUI の出力画面、`all` の残りの集約（資産・消込・照合・契約・納税者・法定保存・保存先・構成員は欠落として明示）、trace/all の射影性能（T10-12）は残り。hledger は T15-02、専門家向け資料は T15-03 | 最小入口 |
| T10-09 | 受入の筋書き（25.7）と AC-001〜AC-099 | 一部 | テストのある AC は [`test/Acceptance/Coverage.md`](../../test/Acceptance/Coverage.md) | 同表で「なし」の AC | — |
| T10-10 | 13.14 の 13 項目（25.13） | 未着手 | — | 初回リリースの判定 | — |
| T10-11 | 性質テスト P-01〜P-24（13 章） | 一部 | P-01・P-02・P-03・P-09・P-17（統合の決定性）・P-18（受信順序・重複、Anti-Entropy の照合を含む）・P-19（Quarantine の受理・拒否）・P-20（封印・署名・鍵包装・改ざん拒否）・P-21（失効 Epoch）・P-22・P-23・P-24 | P-04〜P-08・P-10〜P-16 は後回し | 痩せ版の範囲は完了 |
| T10-12 | 性能の測定（12.4） | 一部 | `bench/`（tasty-bench：実行時間と割り当て量。`just bench-save`・`just bench-compare`） | 12.4 の目標値との照合 | — |
| T10-13 | 公開ドキュメント（12.7） | 未着手 | — | 公開ドキュメントの作成 | `CHANGELOG.md` は雛形のまま |
| T10-14 | 処理時間の表示：全体の時間と件数（11.7.3、UX-020） | 未着手 | — | `Infrastructure/Timing.timed`（単調な時計・`evaluate . force`）、レスポンス DTO と読み取りモデルの `NFData`、完了の行 | — |
| T10-15 | 処理時間の表示：内訳（読込・再生・保存・照会）（11.7.3） | 未着手 | — | 基盤層が段階ごとに `TimingSink` に書く。T10-14 の後 | — |
| T10-16 | TUI：マスタ画面（拠点・科目・取引先・仕訳辞書のタブ）、全画面共通の `m`、受理キーから生成する下部のキー案内（11.7、FR-MST-006） | 完了 | `Query/MasterView`（科目表・拠点・取引先の一覧）・`Interface/Controller/{Keys,Journal/JournalList,Master/MasterList}`・`Interface/Catalog/{Keys,Master/MasterList}`・`Interface/Presenter/Master/MasterList`・`Interface/View/Master/MasterList`（`Brick.Widgets.Table`）・`Tui`（全画面のキーを `Brick.Keybindings` で振り分け）。AC-097 | — | 仕訳辞書のタブは T11-01 で実装 |
| T10-17 | TUI：マスタの項目を受ける入力欄の候補と、`Ctrl+Space` で重ねて開くマスタ（11.7、FR-MST-007） | 一部 | `Query/MasterView`（`suggest*`）・`Interface/Controller/Master/Lookup`・`Interface/{Catalog,Presenter,View}/Master/Lookup`・`Interface/Forms`（`fieldLookup`）・`Tui`。AC-098 | 端末ごとの `Ctrl+Space` の届き方（`Ctrl+@` も受け付ける）は手元の端末で確かめる | — |
| T10-18 | TUI：マスタ画面からの拠点・科目・補助科目・取引先の登録・変更・使用の停止と再開（11.7、FR-MST-008） | 完了 | `Interface/{Controller,Catalog,Presenter}/{Master,Chart}/*`（ユースケースごと 18）・`Interface/Forms`（`masterForm`）・`Tui`。AC-099 | — | 仕訳辞書の編集は T11-01 で実装 |

## Phase 11：仕訳辞書（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T11-01 | 仕訳辞書（JournalTemplate、6.23.4。MS8） | 一部 | `Domain/JournalTemplate` 集約・参照検証・展開（下書きのみ）、Book 統合・Codec、Application 5 入口、Query、TUI マスタ画面の仕訳辞書タブでの編集と `a` 展開 | CLI `owl master template`、失敗説明の文言（現状は規則名のみ、マスタ共通）、`owl export all` への含有、trace の TPL ノード | — |

## Phase 12：Full Mesh・Discovery Lease・Actor/承認（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T12-01 | 10 台規模の Full Mesh | 一部 | 接続計画 `hushway::mesh`（発見の重複除去・自端末／未指定アドレスへの接続拒否・容量・期限・失敗時の指数バックオフ・認証済み重複接続の決定的な解消・認証済み相手への再接続抑制）と node への組み込み、10 台の全結合のシミュレーション（45 接続） | 実 QUIC／mDNS／LAN での 10 台同期（VM の UDP 制限で未検証）。待ち受けアドレスが未指定（`0.0.0.0`）のときは mDNS の A レコードが使えないため、実 LAN では明示的な待ち受け IP の指定か、インターフェースアドレスの選択が要る | — |
| T12-02 | 所在の共有と Discovery Lease（6.21.5） | 一部 | Lease の判定（組織・帳簿・保存先への束縛、世代によるフェンシング、期限・時計のずれ、同じ世代の競合の不信、再走査の理由）と候補の絞り込み（全体のハッシュだけで同一と確定）、署名付き告知の検証（構成員の署名鍵・Epoch・範囲）とローカル保存、Gossip／IPC での中継（認証済み接続だけ、hushway は中身を解釈しない）、担当の取得（`claimLease`）。走査側は Phase 13 で実装（`owl storage scan`：担当判定→告知→hushway 走査→全体ハッシュで特定した所在と検証の記録。他端末が担当の間は `--force` の明示要求だけ再走査） | 実 LAN での告知の伝播 | — |
| T12-03 | hasskey の API の追加（呼出し側のチャレンジ・assertion の取出し・保存した assertion の再検証、6.25.10） | 完了 | `authenticateChallenge`・`AssertionEvidence`・`verifyEvidence`・`es256KeyBytes`／`es256KeyFromBytes` | — | — |
| T12-04 | 利用者と本人確認（ActorRegistry・`ActorClaim`・承認の検証・Quarantine の「承認」・`owl actor`、6.25） | 一部 | ActorRegistry の Book 統合（Membership と同じ Epoch、サインイン／アウトは Epoch を進めない）、`ActorClaim` の Tx 形式（名乗りは従来形式のまま）と承認・所有の証明のダイジェスト、`credentialProofs` の保存、hasskey による証拠の検証（RP ID・UV・署名）と登録・認証の IO、下書き→承認→確定の二段実行（失敗時は変更しない）、承認必須の操作の確定時の強制、受信側の検証（Quarantine の承認段と読込時の検証：改変・移し替え・停止後の承認・証明の欠落・承認なしの必須操作を拒否）、`owl actor setup / invite / join / list / show / role / retire / passkey revoke / policy` と `owl signin / signout / whoami`、既定の利用者の設定と端末ローカルのセッション、主体の段を区別する表示 | 実機のスマートフォンでの登録・サインイン・承認（VM では不可、証拠の検証は固定鍵で作った本物の形の証拠で確認）、TUI のサインイン画面と `owl init` への組み込み、任意の承認 `--approve`、復旧（Organization Root 鍵）へのパスキー初期化の組み込み（受信側の AU7 の検証は実装済み）、鍵の更新（`owl peer rotate-keys`）への承認の組み込み、通常の記帳コマンド全体への主体の段の反映（`owl actor` 系と承認必須の操作では反映済み） | — |

## Phase 13：探索エンジン・NAS/S3 Storage Provider（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T13-01 | Rust の探索エンジン | 一部 | hushway の保存先ファイル探索（`crates/hushway/src/discovery.rs`：再帰列挙・部分／全体ハッシュ・上限と打ち切りの明示・シンボリックリンクを辿らない・決定的な順序）と IPC（`ScanStorage`／`ScanResult`、候補は 256 件ずつ分割、owl 側で所在の形を厳しく検証）、`owl storage scan`（Discovery Lease の担当判定と告知、候補の絞り込みはドメイン、全体ハッシュ一致だけ所在と検証を記録、発見した所在は検証でも読める）。shittaka の探索・類似検索（Phase 21）とは別物で重複しない | 実 NAS／大規模保存先での走査性能、部分ハッシュによる事前絞り込み（現状は全体ハッシュを直接求める）、登録済み・索引済み候補の優先付け | — |
| T13-02 | NAS（SMB・NFS）・S3 互換の Storage Provider | 一部 | NAS（OS マウント済み SMB／NFS。同一性は方式・サーバー・共有名で、マウント先は同一性に含めない。`.owl-storage-id` マーカーで登録済み共有か確かめてから読み書きし、未マウントのフォルダは作らない。`owl storage add nas`、マウント先への取込は NAS の所在として記録）、S3 互換（SigV4 署名・PUT／GET／HEAD／一覧・バージョン管理の確認は応答で確かめられた場合だけ。認証情報は OS 資格情報ストアに保存し Tx・Manifest・ログ・平文設定に書かない。原本は原本ごとの鍵で暗号化し EEK で包んで置き、読み直して照合してから所在を記録する `owl storage put`。自動複製はしない）、接続設定は端末ローカル（`.owl/state/storage-providers.json`、認証情報なし）。検証はフォルダと疑似 S3 サーバーまで | 実 SMB／NFS・実 S3／R2 への接続、HTTPS 輸送（証明書検証を含む TLS の直接依存の判断待ち。現状 https のエンドポイントは黙って平文に落とさず未対応として拒否）、Windows の S3 輸送（`network` 非依存のため未対応）、S3 認証情報の受け渡し方法（現状は登録時の環境変数 `OWL_S3_ACCESS_KEY_ID`／`OWL_S3_SECRET_ACCESS_KEY` から OS 資格情報ストアへ移す） | — |

## Phase 14：スキャナ保存・インボイス・仕入税額控除・判断規則・特定電磁的記録（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T14-01 | スキャナ保存の評価 | 一部 | スキャン情報（解像度・階調・色調・大きさ・機器）の記録（`ScanInfo`、証憑登録リクエストから渡せる）、重要書類／一般書類の区分と規則（施行規則第2条第6項・第7項、200dpi・256階調は規則データ）による評価、紙原本廃棄の要件判定（廃棄は勧めない）。一次資料：e-Gov 電子帳簿保存法施行規則（2026-12-19 確認） | 書類区分の対応付け（銀行明細・カード明細・支払通知・貸方／借方通知書を重要書類とした点）は国税庁案内の例を広げた設計判断で yu レビュー待ち。検索要件は検索索引の保存措置記録がある場合だけ満たす（ダウンロード要求対応による緩和は未評価）。CLI/TUI 表示 | — |
| T14-02 | インボイス制度の登録状況 | 一部 | 登録状況の確認記録（形式検証と実在確認の区別、確認日時・参照元、取引時点の判定、最新確認の優先と履歴保持）、適格請求書の記載事項評価（発行者・登録番号・取引年月日・取引内容・税率別内訳・合計。未確認抽出と内訳不一致は要確認）。一次資料：国税庁 No.6497・インボイス Q&A 問113（2026-12-19 確認） | 公表サイトへの実照会連携は作らない（利用者が確認を記録する）。受領者名は簡易適格請求書等で不要なため注記のみ（yu レビュー待ち）。CLI/TUI 入口 | — |
| T14-03 | 仕入税額控除と経過措置 | 一部 | 登録状況で分ける控除判定（適格請求書等保存方式／経過措置 80・70・50・30% と相手別上限 10億円→1億円。割合・期間・上限は規則データ、境界日テスト済み）、前提未回答は要確認・否認は控除不可、簡易課税・2割／3割特例・免税は対象外、丸めは一度だけ記録、再評価は置き換え記録。一次資料：国税庁インボイス Q&A 問113（令和8年4月改訂、2026-12-19 確認、消費税法第30条第7項・平成28年改正法附則第52条・第53条） | 少額特例・古物商特例等の例外は未評価（警告なし）。CLI/TUI 入口 | — |
| T14-04 | 判断規則と自動提案（6.7.5） | 一部 | 判断規則を会計方針の版の一部として保持（条件＝事実の種類・取引先・摘要部分一致・金額範囲・観測元口座、結果＝処理区分と割合による明細雛形）、方針採用時の検証（重複・supported 外・借方貸方の割合合計）、純粋・決定論的な `applyRules`（複数一致では提案を作らない、並び順によらない）、帳簿からの提案入口（`ruleProposalFor`）。自動提案は確定しない | `autoConfirm` 規則の確定まで行う設計書 6.7.5 の記述と「利用者確認なしに確定しない」指示の緊張は yu レビュー待ち（現状は印だけ記録し確定しない）。提案を判断として記録する CLI/TUI 入口 | — |
| T14-05 | 特定電磁的記録（令和 7 年度改正）の税務上の効果 | 一部 | 制度の区別を一次資料で確認して実装（2026-12-19）：特定電磁的記録の効果は重加算税の10%加重措置の適用除外（電子帳簿保存法第8条第5項、令和9年1月1日施行、国税庁一問一答 問65・問79）、過少申告加算税の5%軽減は優良な電子帳簿（同法第8条第4項）、青色申告特別控除は令和8年分まで最大65万円・令和9年分から最大75万円（租税特別措置法第25条の2、国税庁 No.2072 と届出案内）。到達可能区分・対象可否を規則データと前提回答で判定し、未回答・保存措置記録なしは要確認 | 個人事業者の重加算税除外は令和8年分からと案内されるが法施行は令和9年1月1日のため、令和8年分の判定は要確認にしている。CLI/TUI 入口 | — |

## Phase 15：税務調査向けの出力・hledger 形式の出力・専門家に見せる資料（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T15-01 | 完全な税務調査向けの出力（会計記録・判定・訂正の履歴・監査の証跡） | 一部 | `owl export inspection`（JSON／テキスト。仕訳・マスタ・報告・証憑メタデータ・判断の詳細・税務判定と登録確認（規則の版・出典・確認状態）・法定保存の分類／義務／措置／申告／評価・納税者属性・採用規則・訂正／反対／調整の履歴・監査の証跡（trace）・要確認一覧・平文と保証でない旨の注記。原本は含めず欠落を明示）と、`owl compliance export` の一式への `complete.json` 同梱（最小版は置き換えず区画追加、設計書 6.20.8）。科目・取引先の部分フィルタは黙って無視せず拒否 | 資産・消込・照合・契約・保存先・構成員の区画（`all` と同じく欠落側）、TUI の出力画面、実地の税務調査での受領確認は未検証 | — |
| T15-02 | hledger 形式の出力 | 一部 | `owl export hledger`（journal 形式、hledger.org の journal manual／SPEC-journal 2026-12-19 確認。借方正・貸方負で取引内合計ゼロをテスト検証、階層科目名、区切り文字・連続空白・改行の置換、下書きは `!`、貸借不一致の下書きは除外して件数を明示、取引先・メモ・owl の ID はタグコメント、欠落（判断の根拠・関係・原本・明細の付随情報）を明示） | 実 hledger バイナリでの読み込みは未検証（この環境に hledger がない）、Beancount 形式は未対応、金額は最小単位整数＋通貨コードで小数表記にはしない（yu レビュー待ち） | — |
| T15-03 | 専門家に見せる資料（6.19.6、FR-RUL-007：青色申告決算書・消費税申告・法人の決算書と内訳明細書などに対応する数字と根拠。任意の出力で、どの操作の条件にもしない） | 一部 | `owl export advisor [blue-return\|income-expense\|consumption-tax\|corporate-statements\|account-breakdown\|business-overview]`（JSON／CSV／テキスト。要確認を先頭に、各数字に導出方法・構成仕訳・明細数を添え、確定仕訳のみ集計、消費税は記録された税務判定の集計のみで判定なき数字は作らない。申告書の様式そのものは作らず、専門家の保証・税務当局の認定でない旨と、任意の出力でどの操作の条件にもならない旨を明記。書類名・付表名の一次資料は国税庁の様式一覧（2026-12-19 確認、出典 URL を資料に含む）） | 未確定：申告書の欄単位の対応付けは一次資料で裏が取れていないため全数字 `mapping_status: undecided` と明記し、推測で欄に当てはめていない。残り：欄対応の確定（様式の精査と yu／専門家の確認待ち。確認を前提にする手順は作らない）、株主資本等変動計算書の内訳、TUI 入口 | — |

## Phase 16：管理会計（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T16-01 | 明細の分類 `LineTags`（拠点・部門・分析軸）、勘定科目ごとの要否、割当の変更、`DimensionView`（6.24.1。MG1〜MG5） | 一部 | `Domain.Management.Tags`（`LineTags`・`Axis`・`AxisRequirement`）、明細への組込み、勘定科目の要否（`SetAxisRequirement`）、転記検証（MG2・MG3）、分析軸と値の集約・使用停止、再分類イベント（MG4）、`DimensionView`（未割当明示・残高照合・変更履歴）、Book 統合・Codec（イベント版 2、版 1 は既定値で補って読む）、失敗文言 E-MGT-001〜005 | CLI/TUI 入口、明細入力での割当指定（Application の入力 DTO）、`owl export all` への含有 | — |
| T16-02 | 部門と部門階層の版（6.24.2。MG6〜MG8） | 一部 | 部門集約、階層の版（循環・重複・未登録の拒否 MG6）、末端だけ割当可能（MG7）、部門ロールアップと組替え表示・拠点×部門集計（MG8） | CLI/TUI 入口 | — |
| T16-03 | 定期取引と発生回の下書き（6.24.3。MG9・MG10） | 一部 | 定期取引集約（仕訳辞書参照・直接明細・周期・金額履歴・停止）、発生回の導出（月末寄せ）、下書き生成（`FromRecurrence`・転記キー・二重防止 MG9、確定しない）、`RecurringView`（未処理・証憑未確認） | CLI/TUI 入口、証憑との紐付け（現状は常に証憑未確認） | — |
| T16-04 | 逆仕訳の予定と期首の取崩しの下書き（6.24.4。MG11〜MG13） | 一部 | 仕訳への `ReversalPlan`、取崩し下書き（貸借反転・タグ引継ぎ・転記キー MG11・MG12、確定しない）、取消・訂正と同じ判断での予定取りやめ（MG13、Book の取消・訂正経路に組込み）、`ReversalView` | CLI/TUI 入口、訂正後仕訳への予定付け替えの入力 | — |
| T16-05 | 確率的資金繰り予測：Kaplan–Meier・離散時間生存モデル・モンテカルロ法・初到達時刻・CFaR・バックテストと評価指標・`ForecastSpec`（6.24.7） | 一部 | `Query.Forecast` 純粋関数（Kaplan–Meier、補対数対数・person-period 集約・IRLS、SplitMix64 による再現可能なモンテカルロ、中央値と予測区間、期日ベース基準、初到達・資金不足確率と Wilson 区間・CFaR・期待ショートフォール・必要な流動性、学習不足時は確率的予測を出さない、MAE/RMSE/MASE/Brier/CRPS/Pinball/被覆率/較正、ローリングオリジン検証と「基準より改善した場合だけ採用可能」） | 帳簿（未消込明細・定期取引）から入力を組み立てる入口と CLI/TUI、取引先区分ごとの推定（現状は全体の推定＋疎な取引先の警告）、説明変数の自動導出 | — |
| T16-06 | 仮想帳簿（6.24.8。MG16・MG17） | 一部 | `Domain.Sandbox`（起点＋仮想イベント列、正本と同じ検証、締め・報告承認／交付・Membership 等は拒否、正本を変えない MG16、報告は承認不可・出力ラベル MG17）、`SandboxView`（起点・差分・古さ） | 端末ローカル保存（`.owl/sandbox/`）と CLI/TUI 入口、起点の祖先だけの再生との接続 | — |

## Phase 17：予算・費用配賦・資金繰り予測の高度なモデル（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T17-01 | 予算と予実差異（6.24.5） | 一部 | `Budget` 集約（版の追記・会計年度の一致検証）、`BudgetVarianceView`（確定／下書き実績の集計、予算にないセルの実績も表示、比率は有理数）、管理会計画面の予算タブ（表・達成率メーター・推移） | CLI/TUI 本体への組み込み（Mode・キー）、予算の入力画面 | — |
| T17-02 | 費用配賦（6.24.6。MG14・MG15） | 一部 | `AllocationRule` の版、`calculateAllocation`（有理数・端数配分・MG14 の性質テスト）、`draftAllocation`（配賦元実績から下書き、転記キーで二重防止 MG15）、`AllocationView`、配賦タブ（表・構成比メーター） | CLI/TUI 本体への組み込み、基準値の入力画面 | — |
| T17-03 | 多状態モデル・BSTS・階層ベイズ（6.24.7.3・6.24.7.5） | 一部 | `Query.AdvancedForecast`：競合リスクの累積発生（Aalen–Johansen）、吸収マルコフ連鎖（基本行列・吸収確率）、部分決済比率、階層ベイズ離散時間ハザード（変量効果の部分プーリング、Metropolis-within-Gibbs、決定的シード）、BSTS（局所線形トレンド＋季節、カルマンフィルタ、予測区間）、複合ポアソン、採用ゲート、予測タブ（区間の帯・スパークライン） | スパイク・アンド・スラブの説明変数選択、収入・支出の誤差共分散、帳簿からの入力組立と CLI/TUI 本体への組み込み、実データでのバックテスト | Scott & Varian (2014)、Aalen & Johansen (1978)、Saini et al. (2024) |

## Phase 18：契約台帳・期限エンジン（一部）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T18-01 | 契約台帳（Contract集約・イベント・Codec・Book統合、6.26） | 一部 | ドメイン・イベント・状態・Codec・テストまで | TUI/CLI・Application層・証憑紐付けは残り | — |
| T18-02 | 期限エンジン（Deadline導出・DeadlineView、6.27） | 一部 | 導出とクエリ・テストまで | 規則データの同梱・休日繰り延べ・入口・完了記録は残り | — |

## Phase 19：制作資産・補助金・法人化/承継・関係当事者・源泉徴収/申告・主体/承継アクセス（未着手）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T19-01 | 制作プロジェクトと制作費の資産計上（ProductionProject・判断記録・Asset連携、6.28） | 未着手 | — | 項目の実装 | 設計のみ |
| T19-02 | 補助金・助成金の記録と収益認識・圧縮記帳の判断（6.28） | 未着手 | — | 項目の実装 | 設計のみ |
| T19-03 | 法人化・事業承継・事業譲渡の承継イベントと開始残高の系譜（6.29） | 未着手 | — | 項目の実装 | 設計のみ |
| T19-04 | 関係当事者の登録・取引・私的利用の按分・集計（6.29） | 未着手 | — | 項目の実装 | 設計のみ |
| T19-05 | 源泉徴収の記録・納付・消込と期限連携（6.30） | 未着手 | — | 項目の実装 | 設計のみ |
| T19-06 | 申告の記録と訂正申告・更正・帳簿との差異の記録（6.30） | 未着手 | — | 項目の実装 | 設計のみ |
| T19-07 | エージェント主体の登録・起票と承認の分担・失効（6.31） | 未着手 | — | 項目の実装 | 設計のみ |
| T19-08 | 承継アクセスの方針と鍵の承継（6.31） | 未着手 | — | 項目の実装 | 設計のみ |

## Phase 20：ロイヤリティの変動対価・決算期変更/廃業/清算・継続企業の評価記録（未着手）

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T20-01 | ロイヤリティの変動対価の見積り・制約・報告照合（6.28） | 未着手 | — | 項目の実装 | 設計のみ |
| T20-02 | 決算期変更・短縮事業年度、廃業・清算（6.29） | 未着手 | — | 項目の実装 | 設計のみ |
| T20-03 | 継続企業の前提の評価記録（6.29） | 未着手 | — | 項目の実装 | 設計のみ |

## Phase 21：探索・類似検索 shittaka（一部）

要件定義 8.31・DEC-041。SQLite の法定検索とは併存させ、置き換えない。P0 より先に完成させる対象にはしない。

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T21-01 | 要件定義（8.31）と DEC-041、NFR-SEC-011 の例外範囲の明示、未決事項の決定 | 完了 | `docs/requirements/08-functional/31-exploratory-search.md`（8.31.6 の決定・8.31.7 の受容）・`29-decisions.md`、設計書 9.9.1・9.13 | — | — |
| T21-02 | `crates/shittaka`：Qdrant Edge 0.9.0 の揮発性の索引（BM25・鍵付きハッシュ・起動時の掃除）と IPC | 一部 | `crates/shittaka/src/{index,ipc}.rs`・`ipc/wire.rs`・`main.rs`、`tests/{index,ipc}.rs`、`proto/owl/search/v1/`、`ci/cargo_audit.py`（勧告の例外。期限 2027-06-30） | Linux・macOS の CI でのビルドとテスト、release ビルドの時間とサイズの計測 | — |
| T21-03 | Haskell 側の射影（Query 層の純粋関数）と候補の照合 | 完了 | `Query.ExploratorySearch`、`test/Query/ExploratorySearchSpec.hs` | — | — |
| T21-04 | shittaka の起動・IPC（Infrastructure） | 完了 | `Infrastructure.Shittaka`・`Infrastructure.Ipc.Search`、`test/Infrastructure/{ShittakaSpec,Ipc/SearchSpec}.hs` | — | — |
| T21-05 | 探索検索のコマンド・画面（Interface）と鮮度・近似の表示、画面での索引の準備と進捗（FR-SRH-013） | 完了 | `owl explore`（`Interface.Controller.Search.Explore`・`Interface.Presenter.Search.Explore`・`messages/search/explore/`）、TUI の探索検索の画面（`/`。`Interface.Tui` の `indexing`・`Interface.View.Search.Explore`）、`Seal`・`Progress`・`Ready`（`search.proto`）、`test/Interface/TuiSpec.hs` | — | — |
| T21-06 | 類似に基づく候補の提示（要件 8.32：似た仕訳・重複の疑い・逸脱・分類・契約） | 未着手 | — | 用途ごとの射影の拡張と読み取りモデル（`*Explanation`） | 要件定義は `docs/requirements/08-functional/32-similarity-suggestions.md` |

## Phase 22：制作台帳（リソース管理）（一部）

要件定義 8.33・DEC-042。制作管理をタスク管理ではなくリソース管理として扱い、実体・ブレイクダウン・状態・見積対実績の 4 要件を会計を核として再定義する。判断系譜モジュール（シグナル・決めごと）は P3。実装は段階ゲート（運用実験、実物の増加、支出説明の必要）の後に行う。

| ID | 項目 | 状態 | 完了範囲 | 残り・未検証 | 関連・備考 |
| --- | --- | --- | --- | --- | --- |
| T22-01 | 要件定義（8.33）と DEC-042、設計書 6.32 | 完了 | `docs/requirements/08-functional/33-production-ledger.md`・`29-decisions.md`、`docs/design/06-domain/32-production-ledger.md` | — | — |
| T22-02 | 運用実験：道具なしの時間記録の継続、ブレイクダウン自動抽出の一致率、原価が意思決定を変えた事例の記録（FR-PLG-014） | 未着手 | — | 実験の実施と指標の記録。前提が崩れたら要件を見直す | — |
| T22-03 | コア実体・ブレイクダウン・状態・見積対実績（6.32） | 未着手 | — | 段階ゲートの後に実装 | 設計のみ |
| T22-04 | 判断系譜モジュール（シグナル・決めごと、P3） | 未着手 | — | コアの後に実装 | 設計のみ |
