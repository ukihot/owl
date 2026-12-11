# 付録D エラーコード

形式：`E-<コンテキスト>-<3桁>`。コードは一度公開したら意味を変えない。`E-STO`・`E-CRY`・`E-SYN`・`E-IPC`・`E-NET`・`E-STP` は `InfrastructureError`、それ以外は `DomainError` または CLI の引数エラーである（3.6）。以下は代表例であり、全件は詳細設計で定める。

| コード | 名称 | 対応する不変条件・要件 |
| --- | --- | --- |
| E-SHR-001 | UnsupportedCurrency | DR-003 |
| E-SHR-002 | AmbiguousId | 5.2 |
| E-SHR-003 | UnknownId | INV-003 |
| E-SHR-004 | WrongReferenceKind（ID の種類が欄と違う） | 5.2 |
| E-SHR-005 | MalformedReference | 5.2 |
| E-SHR-006 | TooShortReference | 5.2 |
| E-SHR-007 | NonPositiveAmount | 5.1 |
| E-SHR-008 | InvalidContentHash | 7 |
| E-SHR-009 | InvalidDateRange | 5.1 |
| E-ACC-001 | DuplicateAccountCode | A1 |
| E-ACC-002 | NotPostable | A3 |
| E-ACC-003 | AttributeLocked | A5 |
| E-ACC-004 | AccountInUse | A6 |
| E-ACC-005 | DuplicateSubaccountCode | A8 |
| E-ACC-006 | SubaccountAccountMismatch | A9 |
| E-ACC-007 | RequiredSubaccountMissing | A9 |
| E-MST-001 | InvalidPrimaryOffice | MS1 |
| E-MST-002 | InvalidOfficeDates | MS2 |
| E-MST-003 | UnknownCounterparty | J13, MS4 |
| E-MST-004 | InactiveMasterReference | MS4 |
| E-MST-005 | InvalidRegistrationNumber | MS7 |
| E-MST-006 | AmbiguousCounterpartyName（同名の有効な取引先が複数） | MS4 |
| E-MGT-001 | RequiredAxisMissing | MG2 |
| E-MGT-002 | DimensionValueNotEffective（会計日に有効でない・使用停止） | MG3 |
| E-MGT-003 | DepartmentNotLeaf / DepartmentClosed | MG7 |
| E-MGT-004 | HierarchyCycle | MG6 |
| E-MGT-005 | OccurrenceAlreadyPosted | MG9 |
| E-MGT-006 | ReversalAlreadyPosted | MG11 |
| E-MGT-007 | AllocationAlreadyPosted（P2） | MG15 |
| E-MGT-008 | InvalidAllocationBasis（基準の合計が 0・負の基準） | MG14 |
| E-MGT-009 | SandboxNotIssuable（仮想帳簿の報告の承認・交付） | MG17 |
| E-MGT-010 | InvalidForecastSpec（試行回数・期間・乱数の種の欠落） | 6.24.7.7 |
| E-PRD-001 | OverlappingFiscalYear | PR1 |
| E-PRD-002 | DateOutsideFiscalYears | PR3 |
| E-EVD-001 | DuplicateEvidence | E1 |
| E-IMP-001 | AlreadyImported | FR-IMP-005 |
| E-IMP-002 | ProfileMismatch（必須列の欠落等） | FR-IMP-004 |
| E-MAT-001 | TargetRetracted | I2 |
| E-EVT-001 | ConfirmedFactImmutable | F1 |
| E-EVT-002 | ReasonRequired | F6 |
| E-POL-001 | RetroactivePolicy | PO2 |
| E-DEC-001 | UnsupportedTreatment（manual 未指定） | D5 |
| E-DEC-002 | AlreadySuperseded | D2 |
| E-JNL-001 | Unbalanced | J1 |
| E-JNL-002 | CurrencyMismatch | J3 |
| E-JNL-003 | UnknownAccount | J4 |
| E-JNL-004 | InactiveAccount | J4 |
| E-JNL-005 | PeriodClosed | J5 |
| E-JNL-006 | DuplicatePostingKey | J7 |
| E-JNL-007 | AlreadyReversed | J8 |
| E-JNL-008 | HasActiveClearings | J10 |
| E-JNL-009 | PossibleDuplicate | 6.8.3 |
| E-JNL-010 | DuplicateEntryId | 6.8 |
| E-JNL-011 | NotDraft | 6.8 |
| E-JNL-012 | LineNotFound | 6.8 |
| E-JNL-013 | ReversalOnlyViaReverse | J8 |
| E-JNL-014 | OriginKindMismatch | 6.8 |
| E-JNL-015 | NoDebitLine | J2 |
| E-JNL-016 | NoCreditLine | J2 |
| E-JNL-017 | InactiveSubaccount | A9 |
| E-JNL-018 | OpeningNotOnFirstDay | 6.8 |
| E-JNL-019 | OpeningExists | 6.8 |
| E-JNL-020 | NotPosted | J8 |
| E-JNL-021 | CannotReverseReversal | J8 |
| E-JNL-022 | ReversalBeforeOriginal | J8 |
| E-JNL-023 | HasActiveAdjustments | J10 |
| E-JNL-024 | CannotAmendAdjustment | 6.17 |
| E-JNL-025 | AmendmentBeforeOriginal | 6.17 |
| E-JNL-026 | AmendmentOnlyViaCommand | 6.17 |
| E-JNL-027 | CorrectionGroupMismatch | 6.17 |
| E-JNL-028 | NoEffectiveChange | 6.17 |
| E-CLR-001 | OverClearing | C2 |
| E-CLR-002 | AccountOrRoleMismatch | C1 |
| E-CLR-003 | AppliedBeforeOrigin | C3 |
| E-CLR-004 | AppliedInClosedPeriod | C4 |
| E-CLR-005 | AlreadyCancelled | C5 |
| E-REC-001 | AlreadyPaired | R1 |
| E-AST-001 | NotCapitalized | AS1 |
| E-AST-002 | NotAvailableForUse | AS2 |
| E-AST-003 | AlreadyDisposed | AS6 |
| E-CLS-001 | CloseBlocked | FR-CLS-011 |
| E-CLS-002 | Unacknowledged | FR-CLS-012 |
| E-CLS-003 | AlreadyClosed | FR-CLS-015 |
| E-CLS-004 | PreviousPeriodOpen | 6.11.2 |
| E-CLS-005 | ReopenOrder | CL2 |
| E-CHG-001 | ChangeCategoryRequired（確定判断の改訂に変更区分がない） | FR-CHG-001, C1 |
| E-CHG-002 | AssessmentConclusionRequired | FR-CHG-002, FR-CHG-003 |
| E-RPT-001 | ReportImmutable | RV1 |
| E-RPT-002 | NotApproved（承認前の交付） | RV3 |
| E-RPT-003 | AlreadyIssued（交付済みの版の差し替え） | RV4 |
| E-TXP-001 | OverlappingTaxPeriod | TP1 |
| E-TXP-002 | ProfileMissing（課税期間の属性がない） | TP3 |
| E-RUL-001 | RuleGap（規則なし・重複・下書きのみ。判定は NeedsReview） | FR-RUL-003 |
| E-RUL-002 | MissingVerification（確認日のない PrimarySourceChecked） | FR-RUL-003 |
| E-PRS-001 | UnclassifiedEvidence | FR-PRS-001 |
| E-PRS-002 | ObligationActive（保存義務の残る所在・値の削除） | FR-PRS-007, ST3 |
| E-STG-001 | DuplicateStorageIdentity | ST6 |
| E-STG-002 | CredentialInIdentity | ST1, FR-STG-007 |
| E-MEM-001 | LastOwner | MB1 |
| E-MEM-002 | NotPermitted（ManageMembership がない） | MB2 |
| E-MEM-003 | AlreadyRevoked | MB3 |
| E-MEM-004 | InvitationInvalid（使用済み・期限切れ・試行回数の超過） | 9.10.3 |
| E-ACT-001 | ApprovalRequired（本人確認を求める操作に承認がない） | AU5 |
| E-ACT-002 | ApprovalUnavailable（ネットワーク・Bluetooth・未対応の OS・中断・タイムアウト。理由を区別して示す） | AU5, 6.25.10 |
| E-ACT-003 | ApprovalInvalid（別の Tx への承認・client data・RP ID・UP・UV・署名） | AU3 |
| E-ACT-004 | UnknownActor / ActorRetired | AU4 |
| E-ACT-005 | CredentialRevoked / UnknownCredential | AU4 |
| E-ACT-006 | ApproverNotPermitted（求める役割がない） | AU5 |
| E-ACT-007 | LastOwnerCredential（最後の Owner・最後のパスキー、パスキーを持つ Owner のいない方針の変更） | AU1, AU2 |
| E-ACT-008 | AlreadyRetired / AlreadyRevoked | AU8 |
| E-ACT-009 | SessionInvalid（別の端末・祖先にない・サインアウト後・期限外のセッション） | AU10 |
| E-ACT-010 | InvitationInvalid（使用済み・期限切れ・秘密の不一致・対象の変更） | AU9 |
| E-ACT-011 | CredentialProofInvalid（足すパスキーの所有の証明がない・同じ Tx の公開鍵で検証できない・別の用途の署名） | AU12 |
| E-ACT-012 | CredentialAdditionNotAuthorized（すでにパスキーを持つ利用者への、権限のない追加） | AU13 |
| E-RED-001 | NotRedactable | 9.15 |
| E-HIS-001 | UnknownRef | 6.14.1 |
| E-STO-001 | Locked | 9.5 |
| E-STO-002 | Stale（判断に使った末端が古い） | 9.5 |
| E-STO-003 | UnsupportedFormat | DR-043 |
| E-STO-004 | Diverged（帳簿全体に効く操作の拒否） | FR-DST-009 |
| E-STO-005 | WriteFailed（容量不足等） | NFR-REL-002 |
| E-STO-006 | ManifestMismatch（更新拒否） | FR-VER-006, CHK-INT-04 |
| E-STO-007 | RestoreTargetNotEmpty | NFR-BKP-005 |
| E-CRY-001 | KeyStoreUnavailable | 9.8.2 |
| E-CRY-002 | KeyNotFound（鍵の版がない） | 9.8 |
| E-CRY-003 | DecryptFailed | NFR-SEC-016 |
| E-CRY-004 | UnknownAlgorithm | CR5 |
| E-SYN-001 | ForeignRepository | 9.11.6 |
| E-SYN-002 | InvalidSignature | 9.3.5 |
| E-SYN-003 | RevokedPeer / Unauthorized | 9.3.5, FR-MEM-003 |
| E-SYN-004 | InvalidMerge | 9.3.5 |
| E-SYN-005 | StaleManifest | 9.4.3 |
| E-SYN-006 | Equivocation | 9.3.4 |
| E-IPC-001 | EngineNotRunning | 9.9 |
| E-IPC-002 | ConnectionRejected（接続元・トークン・版の不一致） | 9.9.3 |
| E-NET-001 | PeerUnreachable | 9.10 |
| E-NET-002 | AuthenticationFailed | 9.10.2 |
| E-STP-001 | ProviderUnreachable | 9.12.1 |
| E-STP-002 | UnsupportedOperation | ST2 |
| E-STP-003 | HashMismatch（原本の取込・取得） | 9.12.2, 9.11.8 |
| E-CLI-001 | InvalidArgument | 11.6 |
| E-CLI-002 | ConfirmationRequired | UX-011 |

---

以上
