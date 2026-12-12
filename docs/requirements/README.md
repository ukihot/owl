# OWL 要件定義書

| 項目 | 内容 |
| --- | --- |
| 製品名称 | OWL |
| 文書名称 | OWL 要件定義書 |
| バージョン | 1.0 |
| 策定日 | 2026年12月4日 |
| 製品形態 | オープンソース会計システム |
| インターフェース | CLI（Command Line Interface） |
| 開発言語 | Haskell（会計・税務・法定保存の中核）、Rust（通信・ファイル探索の内部コンポーネント） |
| 設計方針 | Domain-Driven Design / Clean Architecture |
| 運用方式 | ローカルファースト・中央サーバーなしの P2P |
| 会計思想 | IFRS-oriented Accounting |
| 製品理念 | Accounting you can explain. |

## 目次

- [1. はじめに](01-introduction.md)
- [2. 製品戦略](02-product-strategy.md)
- [3. 基本原則](03-principles.md)
- [4. システムの適用範囲](04-scope.md)
- [5. 用語定義](05-glossary.md)
- [6. 利用者要件](06-users.md)
- [7. 業務要件](07-business.md)
- [8. 機能要件](08-functional/README.md)
  - [8.1. 帳簿管理](08-functional/01-book.md)
  - [8.2. 勘定科目管理](08-functional/02-accounts.md)
  - [8.3. 証憑管理](08-functional/03-evidence.md)
  - [8.4. 外部情報の取込](08-functional/04-ingestion.md)
  - [8.5. 同一性判定およびマッチング](08-functional/05-matching.md)
  - [8.6. 経済的事実の管理](08-functional/06-facts.md)
  - [8.7. 会計方針管理](08-functional/07-policies.md)
  - [8.8. 会計判断管理](08-functional/08-decisions.md)
  - [8.9. 仕訳管理](08-functional/09-journals.md)
  - [8.10. 元帳管理](08-functional/10-ledger.md)
  - [8.11. 債権債務および未消込明細管理](08-functional/11-open-items.md)
  - [8.12. 決済および消込管理](08-functional/12-clearing.md)
  - [8.13. 照合管理](08-functional/13-reconciliation.md)
  - [8.14. 経済的資源および固定資産管理](08-functional/14-assets.md)
  - [8.15. 納税者管理](08-functional/15-taxpayer.md)
  - [8.16. 証憑の保存先管理](08-functional/16-storage.md)
  - [8.17. 法令の規則管理](08-functional/17-legal-rules.md)
  - [8.18. 法定保存管理](08-functional/18-preservation.md)
  - [8.19. 電子取引データ管理](08-functional/19-electronic-transactions.md)
  - [8.20. 保存期間管理](08-functional/20-retention.md)
  - [8.21. 税務調査向けの出力](08-functional/21-inspection-export.md)
  - [8.22. スキャナ保存](08-functional/22-scanner.md)
  - [8.23. マスタ管理](08-functional/23-masters.md)
  - [8.24. 管理会計](08-functional/24-management.md)
  - [8.25. 利用者と本人確認](08-functional/25-actors.md)
  - [8.26. 契約台帳と期限](08-functional/26-contracts-deadlines.md)
  - [8.27. 制作資産と収益の特殊論点](08-functional/27-production-revenue.md)
  - [8.28. 事業者のライフサイクルと関係当事者](08-functional/28-entity-lifecycle.md)
  - [8.29. 源泉徴収と申告後の事象](08-functional/29-tax-filing-events.md)
  - [8.30. エージェント主体と承継時のアクセス](08-functional/30-agent-succession-access.md)
- [9. 追跡可能性に関する要件](09-traceability.md)
- [10. 訂正および取消に関する要件](10-correction.md)
- [11. 会計期間および締め管理](11-closing.md)
- [12. 財務報告要件](12-reporting.md)
- [13. 会計上の差分管理](13-semantic-diff.md)
- [14. 履歴および時点管理](14-history.md)
- [15. 端末間の同期に関する要件](15-synchronization.md)
- [16. 税務に関する要件](16-tax.md)
- [17. CLIおよびUX要件](17-cli-ux.md)
- [18. データ要件](18-data.md)
- [19. 外部連携およびデータエクスポート](19-export.md)
- [20. 非機能要件](20-non-functional.md)
- [21. 整合性に関する共通要件](21-integrity.md)
- [22. 代表的なユースケース](22-use-cases.md)
- [23. テストおよび品質保証要件](23-testing.md)
- [24. MVPの定義](24-mvp.md)
- [25. MVP受入基準](25-acceptance.md)
- [26. 製品評価指標](26-evaluation.md)
- [27. 開発上の制約](27-constraints.md)
- [28. 基本設計への引継事項](28-design-handover.md)
- [29. 採用仕様および決定事項](29-decisions.md)
- [30. 本書の策定上の前提](30-assumptions.md)
- [31. 要件変更時の判断基準](31-change-criteria.md)
- [32. OWLが目指す完成像](32-vision.md)
