# 14. 実装順序

各 Phase は TDD（テストを先に書き、落ちることを確かめてから実装する）で進め、Phase の終わりに P-06（その時点で存在するコマンドに限る）を通して、レビューを受ける。

Rust の hushway は、単体で閉じる部分（workspace・阻止条件の確認・QUIC の通信路・Gossip・Anti-Entropy の照合）を Haskell の Phase 3〜6 と並行して先に進める。IPC と `owl serve` との結合は Phase 7 の順序で行う。

Phase の番号と優先度は別物である。**P0 の機能はすべて Phase 2〜10 で完成させ**、Phase 11〜16 には P1 の機能だけを置き、P2 の機能は Phase 17 以降に置く。

| Phase | 優先度 | 内容 | 既存の資産 | 完了条件 |
| --- | --- | --- | --- | --- |
| 0 | — | 会計の中核（既存の実装）：共有カーネル、Book・Account・Period、Evidence、Ingestion、Fact、Policy、Decision、Ledger、Clearing、Reconciliation、Closing、Reporting、Asset、`OpenItemView`、平文の JSON Tx の保存と `linearize`・`mergeBranches` | — | 既存のテストがすべて通る |
| 1 | — | 文書の整備：要件定義書・基本設計書・CLAUDE.md | — | 文書間に食い違いがない。レビューが終わるまで、既存の会計ドメインに大規模な変更を加えない |
| 2 | P0 | 会計上の変更の管理（6.17）：仕訳の訂正方式（取消・訂正・差額修正）、変更区分、評価判断（誤謬・重要性）、報告版の承認・交付、`KnownOn` と時点の区別、修正した報告版（修正再表示・遡及適用・組替え）と期間別影響額 | Decision・Ledger・Reporting・`Correction` | J・C・E・M・K・RV・RS の不変条件のテスト。AC-066〜AC-071 |
| 3 | P0 | 証憑と法定保存のドメイン（純粋）：Evidence の拡張（原本・業務上の書類・Waiver）、Taxpayer（課税期間ごとの属性・`ConsumptionTaxMethod` の履歴）、LegalRule（版・出典・確認状態・規則のデータ）、Preservation（保存義務・措置・評価・保存期間・電子取引データの検索要件と免除の評価）、Storage（所在と検証）、Tax の P0 部分、Master（拠点・取引先）、Book/Account の補助科目と取引先 ID 参照 | `Domain/Evidence.hs` | 法令の境界値とマスタ不変条件のテスト。規則を足しても過去の判定が変わらない。判断できない条件は `NeedsReview`。AC-072〜AC-082, AC-092〜AC-096 のドメイン部分 |
| 4 | P0 | ローカルの Storage Provider、原本の取込と検証、暗号化した検索用の索引、電子取引データの検索、**最小限の税務調査向けの出力** | `Query/*` | 未対応の操作を成功として扱わない。原本が取れないときに欠落を隠さない。AC-072〜AC-082 |
| 5 | P0 | Canonical Store（Envelope・Tx DAG・Manifest・原子的な書込・読込と検証・形式の版）、バックアップと復元 | `Store.Tx`（ロック・fsync・rename）、`linearize`、`Codec` | Git なしで記帳・検証・バックアップ・復元ができる。9.5.3 の障害の注入。AC-091 |
| 6 | P0 | 暗号（正規化 JSON・Ed25519・XChaCha20-Poly1305・鍵の保管・包装・更新・復旧コード）、状態キャッシュ（9.13、DEK で暗号化するので暗号の後）、データ移行（9.16） | `Codec` | 改ざん・鍵違い・別の帳簿への差替えの異常系（P-20）。移行の照合がすべて一致する |
| 7 | P0 | Rust の workspace（`crates/`、`rust-toolchain.toml`、`Cargo.lock`）、IPC（Protocol Buffers）、`owl serve` とプロセスの監視、justfile、CI（quiche の下限・`cargo audit`） | — | Rust のプロセスが落ちても記帳が続く。IPC の接続元・トークン・版の不一致を拒否する |
| 8 | P0 | **最初に、使用する quiche（0.29.3 以上）の公開 API で TLS Exporter の値を取り出せることを実際のコードで確かめる（阻止条件。取り出せなければ代わりの方式を作らず、決定事項としてレビューに出す）**。そのうえで 2 台の接続、Peer の認証（9.10.2）、ペアリング（9.10.3）、Membership と失効 | — | 未登録・失効済み・組織・帳簿・Epoch の不一致を拒否する。別の接続の証明を再利用できない。AC-084 |
| 9 | P0 | 2 台の同期（Manifest・Gossip・Anti-Entropy・転送・Quarantine・昇格）、決定論的な統合 Tx と Attestation、解決 Tx、原本の明示的な取得 | `mergeBranches`（統合の順序を 9.3.3 の規則に改める） | 切断・再送・巻き戻し・Equivocation・遅れて届いた Tx のテスト。P-17〜P-21。AC-083, AC-085〜AC-090 |
| 10 | P0 | CLI（`Interface`）の全コマンドと日本語表示、マスタ画面（拠点・科目・取引先・仕訳辞書タブと実キーに基づく案内）、受入の筋書き（25.7）、性能測定（12.4）、公開ドキュメント（12.7） | — | AC-001〜AC-099。25.13 の 13 項目（13.14）。**ここで P0 が揃い、初回リリースの判定を行う** |
| 11 | P1 | 仕訳辞書マスタ（6.23.4） | Phase 3 の Master・Account | 辞書の展開だけでは確定しない。変更後も既存仕訳が変わらない |
| 12 | P1 | 10 台規模の Full Mesh、所在の共有と Discovery Lease（6.21.5）、利用者と本人確認（6.25。hasskey の API の追加を含む） | Phase 8 の Membership、`packages/hasskey` | 10 台で同期できる。同じ保存先を重複して走査しない。承認の改変・移し替え・停止後の承認を受信側が拒否し、本人確認できないときに承認なしの確定へ切り替わらない（AC-100〜104） |
| 13 | P1 | Rust の探索エンジン、NAS（SMB・NFS）・S3 互換の Storage Provider | — | 未対応の操作の記録、到達不能・権限不足の表示 |
| 14 | P1 | スキャナ保存の評価、インボイス制度の登録状況、仕入税額控除と経過措置、判断規則と自動提案（6.7.5） | Phase 3 の規則 | 施行日・経過措置の境界値のテスト |
| 15 | P1 | 完全な税務調査向けの出力（会計記録・判定・訂正の履歴・監査の証跡）、hledger 形式の出力 | Phase 4 の出力 | 欠落を隠さない |
| 16 | P1 | 管理会計（6.24）：明細の分類（拠点・部門・分析軸）と部門階層、定期取引、逆仕訳の予定、確率的資金繰り予測（Kaplan–Meier・離散時間生存モデル・モンテカルロ法・バックテスト）、仮想帳簿 | Phase 11 の仕訳辞書、Phase 2 の取消・訂正、未決済項目（6.10） | 集計が元帳と一致する（MG1）。生成した仕訳は下書き。予測が再現でき、データリークがない |
| 17 | P2 | 予算と予実差異、費用配賦、資金繰り予測の高度なモデル（多状態モデル・BSTS・階層ベイズ） | Phase 16 | 配賦額の合計が配賦元に一致する（MG14）。高度なモデルはバックテストで基準より改善した場合だけ既定にする |
