# 付録C ドメインイベント一覧

| コンテキスト | イベント |
| --- | --- |
| Book | BookCreated, BookSettingChanged, AccountAdded, AccountRenamed, AccountMoved, AccountDeactivated, AccountReactivated, SubaccountAdded, SubaccountChanged, SubaccountDeactivated, SubaccountReactivated, SubaccountRequirementChanged, RuleSetAdopted（法令の規則の写し、6.19）, LabelAttached（6.14.1） |
| Master | OfficeRegistered, OfficeChanged, PrimaryOfficeChanged, OfficeClosed, CounterpartyRegistered, CounterpartyChanged, CounterpartyDeactivated, CounterpartyReactivated, JournalTemplateRegistered, JournalTemplateChanged, JournalTemplateDeactivated, JournalTemplateReactivated（仕訳辞書は P1、6.23） |
| Management | DimensionRegistered, DimensionValueAdded, DimensionValueChanged, DimensionDeactivated, AxisRequirementSet, LineTagsReassigned, DepartmentRegistered, DepartmentClosed, HierarchyVersionAdopted, RecurringRegistered, RecurringAmountChanged, RecurringStopped, ReversalWithdrawn, BudgetEditionRecorded, AllocationVersionAdopted（予算・配賦は P2。発生回・取崩し・配賦の下書きは Ledger の `JournalDrafted`。6.24） |
| Period | FiscalYearAdded |
| Evidence | EvidenceAcquired, DocumentFieldsExtracted, DocumentFieldsConfirmed, EvidenceCounterpartyChanged, EvidenceSuperseded, EvidenceWithdrawn, EvidenceLinked, EvidenceUnlinked, EvidenceWaived, WaiverRevoked |
| Ingestion | StatementImported（取込結果・観測情報・プロファイルの写しを含む）, ObservationIdentified, MatchCandidateRejected, ObservationMarkedDuplicate, ObservationIgnored, ObservationUnresolved |
| Fact | FactRecorded, DraftFactEdited, DraftFactDiscarded, FactConfirmed, FactRevised（`CorrectsRecord` / `AddsInformation`、`KnownOn`）, FactRetracted, FactsLinked, FactLinkRevoked |
| Policy | PolicyVersionAdopted（判断規則を含む） |
| Decision | DecisionProposed, DecisionConfirmed, DecisionProposalWithdrawn, DecisionSuperseded（変更区分・期間別影響額を含む） |
| Change | AssessmentProposed, AssessmentConfirmed, AssessmentSuperseded, AssessmentWithdrawn（誤謬の評価・重要性の判断、6.17.4） |
| Ledger | JournalDrafted, JournalDraftEdited, JournalDraftDiscarded, JournalPosted |
| Clearing | ClearingRecorded, ClearingCancelled |
| Reconciliation | ReconciliationStarted, ItemsPaired, ItemsUnpaired, DifferenceJustified, ReconciliationConfirmed |
| Closing | PeriodClosed, PeriodReopened, FiscalYearClosed, FiscalYearReopened |
| Reporting | ReportFinalized（注記・表題・系譜を含む）, ReportApproved, ReportIssued |
| Asset | ResourceRegistered, AssetValuationEstablished, AssetEstimateRevised, AssetDisposed |
| Taxpayer | TaxpayerRegistered, PeriodProfileRecorded, PeriodProfileCorrected, ConsumptionTaxMethodSelected |
| Tax | TaxAssessed, TaxReassessed, RegistrationChecked（P1） |
| Preservation | EvidenceClassified, ObligationEstablished, RetentionRecalculated, ObligationReleased, PreservationRecorded, SearchArrangementDeclared, ComplianceAssessed, InspectionExported |
| Storage | StorageRegistered, StorageRetired, LocationRegistered, LocationRemoved, EvidenceVerified, AvailabilityObserved |
| Membership | OrganizationCreated, PeerInvited, PeerAdded, PeerRoleChanged, PeerRevoked, DataKeyRotated, OwnerRecovered |
| Actor | ActorRegistered, ActorRoleChanged, ActorRetired, CredentialAdded, CredentialRevoked, ApprovalPolicyChanged, ActorCredentialsReset, ActorInvited, ActorJoined, ActorSignedIn, ActorSignedOut（P1。6.25） |
| Sync | BranchesResolved（解決 Tx の、除外した系列と理由。9.11.7） |
| 例外削除 | Redacted（抹消した値・原本と、保存義務の評価） |

取消・訂正・差額修正は専用のイベントを持たない。`JournalPosted` の `origin`（`ReversalOf` / `CorrectionOf` / `AdjustmentOf`）で表す。これにより「確定仕訳を変更するイベント」が存在しないことを型で保証する（J6）。

統合 Tx はイベントを持たない（9.3.3）。統合を検証した端末は `Attestation` のオブジェクトに記録し、イベントにしない。
