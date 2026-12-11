# OWL 基本設計書

| 項目 | 内容 |
| --- | --- |
| 製品名称 | OWL |
| 文書名称 | OWL 基本設計書 |
| バージョン | 1.0 |
| 作成日 | 2026年12月4日 |
| 入力文書 | OWL 要件定義書（[../requirements/README.md](../requirements/README.md)） |
| 開発言語 | Haskell（GHC 9.14 系 / base 4.22、GHC2024）：会計の中核。Rust（`crates/`。1.100.1）：Peer の通信路 hushway とファイル探索 |
| 設計方法 | Domain-Driven Design / Clean Architecture / Event Sourcing / CQRS / Test-Driven Development |

## 目次

- [1. はじめに](01-introduction.md)
- [2. 採用仕様の具体化](02-decisions.md)
- [3. アーキテクチャ](03-architecture.md)
- [4. 境界づけられたコンテキスト](04-contexts.md)
- [5. 共有カーネル](05-shared-kernel.md)
- [6. ドメインモデル](06-domain/README.md)
  - [6.1. Book（帳簿・勘定科目）](06-domain/01-book.md)
  - [6.2. Period（会計年度・会計期間）](06-domain/02-period.md)
  - [6.3. Evidence（証憑）](06-domain/03-evidence.md)
  - [6.4. Ingestion & Matching（取込・同一性判定）](06-domain/04-ingestion.md)
  - [6.5. Fact（経済的事実）](06-domain/05-fact.md)
  - [6.6. Policy（会計方針）](06-domain/06-policy.md)
  - [6.7. Decision（会計判断）](06-domain/07-decision.md)
  - [6.8. Ledger（仕訳・元帳）](06-domain/08-ledger.md)
  - [6.9. Clearing（債権債務・消込）](06-domain/09-clearing.md)
  - [6.10. Reconciliation（照合）](06-domain/10-reconciliation.md)
  - [6.11. Closing（締め）](06-domain/11-closing.md)
  - [6.12. Reporting（財務報告）](06-domain/12-reporting.md)
  - [6.13. Traceability（会計グラフ・由来・説明）](06-domain/13-traceability.md)
  - [6.14. History（履歴・参照・差分）](06-domain/14-history.md)
  - [6.15. Asset Subledger（経済的資源・固定資産）](06-domain/15-asset.md)
  - [6.16. Tax（税務）](06-domain/16-tax.md)
  - [6.17. Accounting Change（会計上の変更・評価判断・報告版）](06-domain/17-accounting-change.md)
  - [6.18. Taxpayer（納税者）](06-domain/18-taxpayer.md)
  - [6.19. LegalRule（法令の規則）](06-domain/19-legal-rule.md)
  - [6.20. Preservation（法定保存）](06-domain/20-preservation.md)
  - [6.21. Storage（証憑の保存先と所在）](06-domain/21-storage.md)
  - [6.22. Membership（組織と端末）](06-domain/22-membership.md)
  - [6.23. Master（拠点・取引先・仕訳辞書）](06-domain/23-master.md)
  - [6.24. Management（管理会計）](06-domain/24-management.md)
  - [6.25. Actor（利用者と本人確認）](06-domain/25-actor.md)
- [7. 整合性検証](07-integrity.md)
- [8. 集約とトランザクション境界](08-transactions.md)
- [9. 永続化・暗号・同期](09-persistence/README.md)
  - [9.1. 正本の構成](09-persistence/01-layout.md)
  - [9.2. 保存オブジェクトと Envelope](09-persistence/02-object.md)
  - [9.3. Tx と Tx DAG](09-persistence/03-tx-dag.md)
  - [9.4. Manifest](09-persistence/04-manifest.md)
  - [9.5. 書込手順](09-persistence/05-write.md)
  - [9.6. 読込・検証・再生](09-persistence/06-read.md)
  - [9.7. 形式の版](09-persistence/07-format-version.md)
  - [9.8. 暗号と鍵](09-persistence/08-crypto.md)
  - [9.9. プロセス構成と IPC](09-persistence/09-process-ipc.md)
  - [9.10. P2P 通信](09-persistence/10-p2p.md)
  - [9.11. 同期](09-persistence/11-sync.md)
  - [9.12. Storage Provider](09-persistence/12-storage-provider.md)
  - [9.13. 派生データ](09-persistence/13-derived.md)
  - [9.14. バックアップと復元](09-persistence/14-backup.md)
  - [9.15. 例外的な削除](09-persistence/15-redaction.md)
  - [9.16. データ移行](09-persistence/16-migration.md)
- [10. アプリケーション層](10-application.md)
- [11. CLI](11-cli.md)
- [12. 非機能設計](12-non-functional.md)
- [13. テスト設計](13-testing.md)
- [14. 実装順序](14-implementation-order.md)
- [15. 要件トレーサビリティ](15-traceability.md)
- [付録A 標準勘定科目 `jp-sole-proprietor`](appendix-a-chart.md)
- [付録B 既定会計方針 `owl-jp-ifrs-oriented@1`](appendix-b-policy.md)
- [付録C ドメインイベント一覧](appendix-c-events.md)
- [付録D エラーコード](appendix-d-errors.md)
