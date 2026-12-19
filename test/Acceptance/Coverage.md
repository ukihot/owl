# 受入条件とテストの対応（13.7）

AC-001〜AC-099（要件定義書）と、その ID を含むテストの対応。テストの ID から作る表で、「あり」は ID を含むテストがあることだけを示し、受入条件をすべて満たしたことは示さない。範囲の表記（例：AC-008〜AC-010）は両端の ID だけを数える。テストを足したら、この表も更新する。

| 受入条件 | テスト | 状態 |
| --- | --- | --- |
| AC-001 | — | なし |
| AC-002 | — | なし |
| AC-003 | `test/Domain/Ledger/JournalSpec.hs` | あり |
| AC-004 | `test/Domain/Ledger/JournalSpec.hs` | あり |
| AC-005 | — | なし |
| AC-006 | — | なし |
| AC-007 | — | なし |
| AC-008 | `test/Application/Command/Transaction/RecordTransactionSpec.hs` | あり |
| AC-009 | — | なし |
| AC-010 | `test/Application/Command/Transaction/RecordTransactionSpec.hs`, `test/Domain/DecisionSpec.hs` | あり |
| AC-011 | — | なし |
| AC-012 | — | なし |
| AC-013 | — | なし |
| AC-014 | `test/Application/Command/Clearing/RecordClearingSpec.hs`, `test/Domain/ClearingSpec.hs` | あり |
| AC-015 | — | なし |
| AC-016 | — | なし |
| AC-017 | — | なし |
| AC-018 | `test/Query/OpenItemViewSpec.hs` | あり |
| AC-019 | `test/Domain/ClearingSpec.hs`, `test/Query/OpenItemViewSpec.hs` | あり |
| AC-020 | `test/Domain/ClearingSpec.hs`, `test/Query/OpenItemViewSpec.hs` | あり |
| AC-021 | — | なし |
| AC-022 | — | なし |
| AC-023 | — | なし |
| AC-024 | — | なし |
| AC-025 | — | なし |
| AC-026 | — | なし |
| AC-027 | — | なし |
| AC-028 | — | なし |
| AC-029 | — | なし |
| AC-030 | — | なし |
| AC-031 | `test/Application/Command/Journal/PostJournalSpec.hs` | あり |
| AC-032 | `test/Domain/Ledger/JournalSpec.hs` | あり |
| AC-033 | — | なし |
| AC-034 | — | なし |
| AC-035 | — | なし |
| AC-036 | — | なし |
| AC-037 | — | なし |
| AC-038 | — | なし |
| AC-039 | — | なし |
| AC-040 | — | なし |
| AC-041 | — | なし |
| AC-042 | — | なし |
| AC-043 | — | なし |
| AC-044 | `test/Domain/ClosingSpec.hs` | あり |
| AC-045 | — | なし |
| AC-046 | `test/Domain/Ledger/JournalSpec.hs` | あり |
| AC-047 | — | なし |
| AC-048 | `test/Domain/ClosingSpec.hs`, `test/Domain/Shared/KernelSpec.hs` | あり |
| AC-049 | — | なし |
| AC-050 | — | なし |
| AC-051 | — | なし |
| AC-052 | — | なし |
| AC-053 | `test/Domain/EvidenceSpec.hs` | あり |
| AC-054 | — | なし |
| AC-055 | — | なし |
| AC-056 | — | なし |
| AC-057 | — | なし |
| AC-058 | — | なし |
| AC-059 | `test/Domain/AssetSpec.hs` | あり |
| AC-060 | `test/Domain/AssetSpec.hs` | あり |
| AC-061 | `test/Domain/AssetSpec.hs` | あり |
| AC-062 | — | なし |
| AC-063 | — | なし |
| AC-064 | — | なし |
| AC-065 | — | なし |
| AC-066 | `test/Application/Command/Decision/RecordDecisionSpec.hs` | あり |
| AC-067 | `test/Application/Command/Decision/RecordDecisionSpec.hs` | あり |
| AC-068 | `test/Application/Command/Decision/RecordDecisionSpec.hs`, `test/Application/Command/Decision/SupersedeDecisionSpec.hs`, `test/Domain/DecisionSpec.hs` | あり |
| AC-069 | `test/Application/Command/Assessment/ConfirmAssessmentSpec.hs`, `test/Application/Command/Assessment/ProposeAssessmentSpec.hs` | あり |
| AC-070 | `test/Application/Command/Reporting/IssueReportSpec.hs`, `test/Domain/ReportingSpec.hs` | あり |
| AC-071 | `test/Query/HistorySpec.hs` | あり |
| AC-072 | `test/Domain/StorageSpec.hs` | あり |
| AC-073 | `test/Domain/EvidenceSpec.hs` | あり |
| AC-074 | `test/Domain/StorageSpec.hs` | あり |
| AC-075 | `test/Domain/TaxpayerSpec.hs` | あり |
| AC-076 | `test/Domain/PreservationSpec.hs` | あり |
| AC-077 | `test/Domain/Preservation/RetentionSpec.hs`, `test/Domain/PreservationSpec.hs` | あり |
| AC-078 | — | なし |
| AC-079 | — | なし |
| AC-080 | — | なし |
| AC-081 | `test/Domain/PreservationSpec.hs` | あり |
| AC-082 | — | なし |
| AC-083 | — | なし |
| AC-084 | `test/Infrastructure/MembershipSpec.hs` | あり |
| AC-085 | `test/Application/Command/MergeSpec.hs`, `test/Infrastructure/Sync/StoreSpec.hs` | あり |
| AC-086 | `test/Application/Command/MergeSpec.hs`, `test/Infrastructure/Sync/StoreSpec.hs` | あり |
| AC-087 | `test/Infrastructure/Sync/StoreSpec.hs` | あり |
| AC-088 | `test/Infrastructure/Sync/StoreSpec.hs` | あり |
| AC-089 | `test/Infrastructure/Sync/FetchSpec.hs`, `test/Interface/CliSpec.hs` | あり |
| AC-090 | — | なし |
| AC-091 | — | なし |
| AC-092 | — | なし |
| AC-093 | `test/Application/Command/Chart/SetSubaccountRequirementSpec.hs` | あり |
| AC-094 | `test/Query/SubaccountBalanceViewSpec.hs` | あり |
| AC-095 | `test/Application/Command/Master/ChangeCounterpartySpec.hs`, `test/Domain/Master/CounterpartySpec.hs` | あり |
| AC-096 | `test/Application/Command/Master/DeactivateCounterpartySpec.hs`, `test/Domain/Master/CounterpartySpec.hs` | あり |
| AC-097 | `Interface.Controller.Keys` | あり |
| AC-098 | `Query.MasterView`・`Interface.Presenter.Master.Lookup` | あり |
| AC-099 | `Interface.Tui` | あり |
