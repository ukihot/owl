# 8. 集約とトランザクション境界

| 集約 | 自ら保証する不変条件 | 他集約の状態を読んで decide で確認する不変条件 |
| --- | --- | --- |
| Book | B2, B3 | — |
| Account | A1〜A4 | A5（Ledger）, A6（Ledger, Clearing）, A7（Clearing） |
| FiscalYear | PR1 | — |
| Evidence / EvidenceLink / Waiver | E1〜E3 | 対象の存在 |
| ImportProfile / ImportBatch / Observation | I1, I3, I4 | I2（Fact） |
| BusinessEvent / FactLink | F1, F2, F4, F6 | F5（Decision） |
| AccountingPolicy | PO1, PO3, PO4 | PO2（Closing） |
| AccountingDecision | D1, D2, D7, D8 | D3（Account）, D4/D5（Policy）, D6（Fact） |
| JournalEntry | J1, J2, J6, J9, J12 | J3（Book）, J4（Account）, J5（Period/Closing）, J7/J8（Ledger 全体）, J10（Clearing）, J11 |
| Clearing | C5, C6 | C1, C3（Ledger）, C2（Clearing 全体）, C4（Closing） |
| Reconciliation | R2, R3 | R1（Reconciliation 全体） |
| PeriodClose | CL1, CL3 | 締め準備（全コンテキスト）, CL2 |
| FinalizedReport | 一意性、RV1〜RV7 | — |
| Assessment | 6.17.5 の C1〜C6・E1〜E4・M1〜M2 | 対象の判断・仕訳・報告版 |
| Taxpayer | TP1〜TP5 | 規則（LegalRule） |
| PreservationObligation / PreservationRecord / ComplianceAssessment | 6.20 の規則 | 証憑・所在・納税者・規則 |
| TaxAssessment | 6.16 の規則 | Fact・Decision・Taxpayer・規則 |
| StorageProvider / StorageLocation | ST1〜ST6 | ST3（Preservation） |
| Membership | MB1〜MB3, MB5 | MB4（Tx DAG の分岐） |
| EconomicResource / AssetValuation | AS2, AS4, AS6 | AS1（Decision）, AS3（Ledger）, AS5（Closing） |

**トランザクション境界の決定**：

- 一つのコマンドが一つの Tx（一つの保存オブジェクト）を生成し、その中に複数集約のイベントを含めてよい（例：判断の確定と仕訳の下書き、取消と消込の取消、締めと報告の確定、原本の取得と所在と検証、端末の失効と鍵の更新）。
- 複数集約にまたがる不変条件（J5, C2 等）は、帳簿全体の状態を入力とする decide で検証する。
- **端末の中**：帳簿単位の排他ロック（9.5）で同時更新を禁止する（NFR-REL-004 が認める方式）。集約をまたぐ検証と書込の間に、同じ端末の他の更新（CLI と `owl serve` の昇格を含む）が割り込まない。
- **端末の間**：ロックを共有しない。各端末は自分の系列に記録し、同期で Tx DAG の分岐として出会う。競合のない分岐は統合 Tx で統合し、競合のある分岐は利用者が解決する（9.11.7）。帳簿全体に効く操作（締め・再開・方針・構成員・鍵）は、分岐中は拒否する（9.5.2）。
- 集約ごとの楽観ロック、Saga、Process Manager、非同期のイベントバスは使わない。受信データの昇格と統合 Tx の作成も、同期的な判断と原子的な保存で行う。
