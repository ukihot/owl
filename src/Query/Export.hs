{- | 読み取りモデル：外部形式への出力（設計書 10.4、FR-EXP-001〜006・FR-INT-003）。

仕訳・確定報告・追跡情報・帳簿全体の現在状態を、符号化前の構造化された値として返す。
CSV・JSON・テキストへの符号化とファイルへの書込は基盤層（'Infrastructure.ExportFile'）が担い、
利用者への文言（平文であること、正本でないこと、欠落の明示）は
プレゼンテーション層がカタログから引く。金額は最小通貨単位の 10 進文字列で表し、
浮動小数点数にも、精度を失う JSON 数値にもしない（DEC-004）。

識別子は短縮形式でなく正式な UUID で出す（外部で突き合わせられるように）。
証憑の原本と所在はどの出力にも含めず、欠落として明示する。
-}
module Query.Export
    ( ExportFormat (..)
    , ExportScope (..)
    , emptyExportScope
    , ExportOmission (..)
    , omissionCode
    , ExportValue (..)
    , ExportTable (..)
    , ExportDocument (..)
    , ExportError (..)
    , journalExport
    , reportExport
    , traceExport
    , allExport
    , inspectionExport
    , hledgerExport
    , AdvisorDocument (..)
    , advisorDocumentCode
    , parseAdvisorDocument
    , advisorExport
    )
where

import Data.Foldable (toList)
import Data.List (partition, sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Ratio (denominator, numerator)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book
    ( BookState
    , bookChart
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookIdentity
    , bookLedger
    , bookLegalRules
    , bookOffices
    , bookPreservation
    , bookReports
    , bookTax
    , bookTaxpayer
    )
import Domain.Book.Account
    ( Account
    , AccountId
    , AccountType (Asset, Equity, Income, Liability)
    , Side (..)
    , SubaccountId
    , accountId
    , accountType
    , code
    , contra
    , findAccount
    , findAllAccounts
    , findSubaccount
    , name
    , openItem
    , parent
    , postable
    , reconcilable
    , status
    , subaccountCode
    , subaccountId
    , subaccountName
    , subaccountRequirement
    , subaccountStatus
    , subaccountsOf
    )
import Domain.Book.Settings
    ( BookInput (..)
    , Entity (..)
    , bookContents
    , bookId
    )
import Domain.Decision
    ( AccountingDecision
    , Calculation (..)
    , DecisionId
    , DecisionInput (..)
    , DecisionKind (Estimate, Measurement, NonRecognition, Recognition, Settlement)
    , DecisionStatus
    , allDecisions
    , decisionBasedOn
    , decisionId
    , decisionInput
    , decisionPolicy
    , decisionReason
    , decisionStatus
    , findDecision
    )
import Domain.Evidence
    ( DocumentFields (..)
    , DocumentKind (..)
    , Evidence
    , FieldReading (..)
    , LinkStatus (..)
    , artifactId
    , artifactMediaType
    , artifactOriginalName
    , artifactSize
    , contentHash
    , evidenceCounterparty
    , evidenceId
    , evidenceKind
    , evidenceStatus
    , findAllEvidence
    , findAllLinks
    , linkStatus
    , linkSubject
    , linkedEvidence
    , originalArtifact
    , readField
    )
import Domain.Ledger.Journal
    ( EntryId
    , EntryKind (..)
    , EntryStatus (..)
    , JournalEntry
    , JournalLine
    , Origin (..)
    , PostingKey (..)
    , accountingDate
    , description
    , entryId
    , entryKind
    , entryStatus
    , findDraftEntries
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineCounterparty
    , lineDueDate
    , lineMemo
    , lineNo
    , lineResource
    , lineSide
    , lineSubaccount
    , origin
    , postingKey
    , reversedBy
    )
import Domain.LegalRule
    ( Condition (..)
    , EffectivePeriod (..)
    , LegalRule (..)
    , LegalRuleRef (..)
    , ReviewStatus (PrimarySourceChecked)
    , Source (..)
    , TaxpayerType (..)
    , adoptedRuleSets
    , ruleIdText
    , ruleSetRules
    , ruleSetVersionText
    , ruleVersionNumber
    )
import Domain.Master.Counterparty
    ( CounterpartyId
    , CounterpartyInput (..)
    , counterpartyContent
    , counterpartyId
    , counterpartyStatus
    , findAllCounterparties
    , findCounterparty
    , registrationNumberText
    )
import Domain.Master.Office
    ( OfficeAddress (..)
    , OfficeInput (..)
    , closedOn
    , findAllOffices
    , isPrimary
    , officeContent
    , officeId
    )
import Domain.Policy (Treatment (..))
import Domain.Preservation
    ( Classification (..)
    , ComplianceAssessment (..)
    , ComplianceResult (..)
    , ObligationInput (..)
    , ObligationStatus (..)
    , PracticeDeclaration (..)
    , PreservationObligation
    , PreservationRecord (..)
    , RetentionRecord (..)
    , allClassifications
    , allComplianceAssessments
    , allDeclarations
    , allObligations
    , allPreservationRecords
    , complianceId
    , obligationCategory
    , obligationEvidence
    , obligationId
    , obligationInput
    , obligationPeriod
    , obligationRetention
    , obligationStatus
    )
import Domain.Preservation.Retention
    ( RetentionComponent (..)
    , RetentionResult (..)
    )
import Domain.Reporting
    ( Figure
    , FinalizedReport
    , ReportBasis (..)
    , ReportId
    , ReportKind (..)
    , ReportRange (..)
    , ReportSpec (..)
    , ReportStatus (..)
    , allReports
    , approvedOn
    , figureAccount
    , figureAmount
    , figureChildren
    , figureContributions
    , figureCredit
    , figureDebit
    , figureEffects
    , figureKey
    , figureLabel
    , finalizedDigest
    , finalizedEdition
    , finalizedId
    , finalizedSpec
    , finalizedStatement
    , findReport
    , issuances
    , reportNotes
    , reportTitle
    , statementCurrency
    , statementFigures
    , statementLimitations
    , statementPolicies
    , statementStatus
    )
import Domain.Shared.Actor (actorNameText)
import Domain.Shared.DateRange (rangeEnd, rangeStart)
import Domain.Shared.Digest (digestAlgorithm, digestHex)
import Domain.Shared.Id (Id (..), Kind (..), LineId (..), displayId, displayPolicyRef)
import Domain.Shared.Money (Money (..), RoundingResult (..), currency, minor, toMoney)
import Domain.Shared.Reason (reasonToText)
import Domain.Shared.Ref (EntityRef (..), displayRef)
import Domain.Tax
    ( DeductionEligibility (..)
    , TaxAssessment
    , TaxAssessmentInput (..)
    , TaxAssessmentStatus (..)
    , TaxBasis (..)
    , TaxCategory (..)
    , allRegistrationChecks
    , allTaxAssessments
    , needsReview
    , taxAssessmentBasis
    , taxAssessmentCalculation
    , taxAssessmentDeduction
    , taxAssessmentDeductionRules
    , taxAssessmentEvaluatedAt
    , taxAssessmentId
    , taxAssessmentInput
    , taxAssessmentRegistration
    , taxAssessmentRules
    , taxAssessmentStatus
    )
import Domain.Tax.Registration
    ( RegistrationCheck (..)
    , RegistrationStanding (..)
    , RegistrationStatus (..)
    )
import Domain.Taxpayer
    ( Filing (..)
    , InvoiceRegistration (..)
    , PeriodProfile (..)
    , ProfileRecord (..)
    , TaxPeriodId
    , TaxPeriodMethod (..)
    , Taxpayer
    , TaxpayerInput (..)
    , currentProfiles
    , findTaxpayer
    , methodHistory
    , profileHistory
    , selectedMethod
    , taxPeriodText
    , taxpayerContent
    , taxpayerId
    )
import Query.Traceability
    ( Edge (..)
    , FigureRef (..)
    , Gap (..)
    , NodeKind (..)
    , NodeRef (..)
    , NodeStatus (..)
    , NodeSummary (..)
    , RelationKind (..)
    , TraceProjection
    , TxRef (..)
    , projectionEdges
    , projectionNodes
    )

import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.LegalRule qualified as LegalRule
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.Office qualified as Office


data ExportFormat = ExportCsv | ExportJson | ExportText | ExportHledgerFormat
    deriving stock (Eq, Show)


-- | 出力範囲（FR-EXP-005）。日付は会計日で、両端を含む。科目はその子孫も含む。
data ExportScope = ExportScope {
    scopeFrom :: Maybe Day
    , scopeTo :: Maybe Day
    , scopeAccount :: Maybe AccountId
    , scopeCounterparty :: Maybe CounterpartyId
    }
    deriving stock (Eq, Show)


emptyExportScope :: ExportScope
emptyExportScope = ExportScope Nothing Nothing Nothing Nothing


-- | 外部形式の制約で出力されない情報（FR-EXP-006）。符号は言語によらない。
data ExportOmission
    = OmissionDecisionRationale
    | OmissionRelations
    | OmissionEvidenceOriginals
    | OmissionFigureContributions
    | OmissionOtherAggregates
    | OmissionRecordDetails
    | OmissionHledgerDetails
    | OmissionAdvisorMapping
    deriving stock (Eq, Show)


omissionCode :: ExportOmission -> Text
omissionCode = \case
    OmissionDecisionRationale -> "decision-rationale"
    OmissionRelations -> "relations"
    OmissionEvidenceOriginals -> "evidence-originals"
    OmissionFigureContributions -> "figure-contributions"
    OmissionOtherAggregates -> "other-aggregates"
    OmissionRecordDetails -> "record-details"
    OmissionHledgerDetails -> "hledger-details"
    OmissionAdvisorMapping -> "advisor-field-mapping"


-- | 符号化前の値。金額は 'ValueText' の 10 進文字列、件数と明細番号だけが整数。
data ExportValue
    = ValueText Text
    | ValueInteger Integer
    | ValueBool Bool
    | ValueNull
    | ValueList [ExportValue]
    | ValueObject [(Text, ExportValue)]
    deriving stock (Eq, Show)


data ExportTable = ExportTable {
    tableColumns :: [Text]
    , tableRows :: [[ExportValue]]
    }
    deriving stock (Eq, Show)


data ExportDocument = ExportDocument {
    documentKind :: Text
    , documentFormat :: ExportFormat
    , documentTable :: Maybe ExportTable
    , documentJson :: Maybe ExportValue
    , documentText :: Maybe Text
    , documentRows :: Int
    , documentOmissions :: [ExportOmission]
    }
    deriving stock (Eq, Show)


data ExportError
    = UnsupportedExportFormat ExportFormat
    | NoFinalizedReport
    | UnknownExportReport ReportId
    | ReportNotInScope ReportId
    | UnknownExportAccount AccountId
    | UnknownExportCounterparty CounterpartyId
    | UnknownExportSubaccount SubaccountId
    | UnsupportedExportScope
    deriving stock (Eq, Show)


-- 値の組み立て ---------------------------------------------------------------

text :: Text -> ExportValue
text = ValueText


integer :: Integer -> ExportValue
integer = ValueInteger


maybeText :: Maybe Text -> ExportValue
maybeText = maybe ValueNull ValueText


idText :: Id k -> Text
idText (Id uuid) = UUID.toText uuid


dayText :: Day -> Text
dayText = T.show


maybeDay :: Maybe Day -> ExportValue
maybeDay = maybeText . fmap dayText


moneyMinor :: Money -> Text
moneyMinor = T.show . minor


currencyText :: Money -> Text
currencyText = T.show . currency


inRange :: ExportScope -> Day -> Bool
inRange scope day =
    all (<= day) (scopeFrom scope) && all (day <=) (scopeTo scope)


scopeValue :: ExportScope -> ExportValue
scopeValue scope =
    ValueObject
        [ ("from", maybeDay (scopeFrom scope))
        , ("to", maybeDay (scopeTo scope))
        , ("account_id", maybeText (idText <$> scopeAccount scope))
        , ("counterparty_id", maybeText (idText <$> scopeCounterparty scope))
        ]


-- | JSON の封筒（FR-INT-003：写しであり正本でないこと、暗号化されないこと）。
envelope :: Text -> ExportScope -> [ExportOmission] -> [(Text, ExportValue)] -> ExportValue
envelope kind scope omissions fields =
    ValueObject
        ( [ ("format", text "owl-export/1")
          , ("kind", text kind)
          , ("copy_not_original", ValueBool True)
          , ("encrypted", ValueBool False)
          , ("scope", scopeValue scope)
          , ("omissions", ValueList (map (text . omissionCode) omissions))
          ]
            <> fields
        )


-- | 表のセル：入れ子は @;@ でつなぎ、欠けた値は空にする（CSV の列は固定）。
cellOf :: ExportValue -> ExportValue
cellOf = \case
    ValueList values -> ValueText (T.intercalate ";" (map cellText values))
    ValueObject _ -> ValueText ""
    ValueNull -> ValueText ""
    value -> value
    where
        cellText = \case
            ValueText value -> value
            ValueInteger value -> T.show value
            ValueBool value -> if value then "true" else "false"
            _ -> ""


tableOf :: [Text] -> [ExportValue] -> ExportTable
tableOf columns rows =
    ExportTable columns [[cellOf (fieldOf column row) | column <- columns] | row <- rows]
    where
        fieldOf column = \case
            ValueObject pairs -> fromMaybe ValueNull (lookup column pairs)
            _ -> ValueNull


-- | 科目とその子孫（科目フィルタは集計科目で絞れるようにする）。
accountWithDescendants :: BookState -> AccountId -> Set AccountId
accountWithDescendants state root = go (Set.singleton root) [root]
    where
        children =
            Map.fromListWith
                (<>)
                [ (p, [accountId account])
                | account <- findAllAccounts (bookChart state)
                , Just p <- [parent account]
                ]
        go seen [] = seen
        go seen (next : rest) =
            let
                fresh = [child | child <- Map.findWithDefault [] next children, Set.notMember child seen]
            in
                go (foldr Set.insert seen fresh) (rest <> fresh)


-- 仕訳（FR-EXP-002） ---------------------------------------------------------

journalColumns :: [Text]
journalColumns =
    [ "journal_id"
    , "line_no"
    , "accounting_date"
    , "entry_status"
    , "entry_kind"
    , "account_id"
    , "account_code"
    , "account_name"
    , "subaccount_id"
    , "subaccount_code"
    , "subaccount_name"
    , "side"
    , "amount_minor"
    , "currency"
    , "description"
    , "counterparty_id"
    , "counterparty_name"
    , "due_date"
    , "memo"
    , "resource_id"
    , "origin_kind"
    , "related_entry_id"
    , "reversed_by_id"
    , "decision_ids"
    , "fact_ids"
    , "evidence_ids"
    ]


journalExport :: ExportFormat -> ExportScope -> BookState -> Either ExportError ExportDocument
journalExport format scope state = case format of
    ExportText -> Left (UnsupportedExportFormat ExportText)
    _ -> do
        rows <- journalRows scope state
        let
            omissions = case format of
                ExportCsv -> [OmissionDecisionRationale, OmissionRelations, OmissionEvidenceOriginals]
                _ -> [OmissionRelations, OmissionEvidenceOriginals]
        pure
            ExportDocument {
                documentKind = "journal"
                , documentFormat = format
                , documentTable = case format of
                    ExportCsv -> Just (tableOf journalColumns rows)
                    _ -> Nothing
                , documentJson = case format of
                    ExportJson -> Just (envelope "journal" scope omissions [("rows", ValueList rows)])
                    _ -> Nothing
                , documentText = Nothing
                , documentRows = length rows
                , documentOmissions = omissions
                }


journalRows :: ExportScope -> BookState -> Either ExportError [ExportValue]
journalRows scope state =
    concat <$> traverse entryRows entries
    where
        entries =
            sortOn
                (\entry -> (accountingDate entry, entryId entry))
                [ entry
                | entry <- findPostedEntries (bookLedger state) <> findDraftEntries (bookLedger state)
                , inRange scope (accountingDate entry)
                ]
        accounts = case scopeAccount scope of
            Nothing -> Nothing
            Just root -> Just (accountWithDescendants state root)
        evidenceBySubject =
            Map.fromListWith
                (<>)
                [ (linkSubject link, [linkedEvidence link])
                | link <- findAllLinks (bookEvidence state)
                , linkStatus link == Linked
                ]
        entryRows entry =
            traverse
                (lineRow entry decisions facts)
                (filter wanted (journalLines entry))
            where
                decisions = originDecisions (origin entry)
                facts = originFacts state decisions
        wanted line =
            all (Set.member (lineAccount line)) accounts
                && all (== lineCounterparty line) (Just <$> scopeCounterparty scope)
        lineRow entry decisions facts line = do
            account <-
                maybe
                    (Left (UnknownExportAccount (lineAccount line)))
                    Right
                    (findAccount (lineAccount line) (bookChart state))
            subaccount <- case lineSubaccount line of
                Nothing -> Right Nothing
                Just subId ->
                    maybe
                        (Left (UnknownExportSubaccount subId))
                        (Right . Just)
                        (findSubaccount (lineAccount line) subId (bookChart state))
            counterparty <- case lineCounterparty line of
                Nothing -> Right Nothing
                Just counterpartyId' ->
                    maybe
                        (Left (UnknownExportCounterparty counterpartyId'))
                        (Right . Just)
                        (findCounterparty counterpartyId' (bookCounterparties state))
            let
                amount = toMoney (lineAmount line)
                evidence =
                    originEvidence evidenceBySubject entry line decisions facts
            pure
                ( ValueObject
                    [ ("journal_id", text (idText (entryId entry)))
                    , ("line_no", integer (fromIntegral (lineNo line)))
                    , ("accounting_date", text (dayText (accountingDate entry)))
                    , ("entry_status", text (entryStatusCode (entryStatus entry)))
                    , ("entry_kind", text (entryKindCode (entryKind entry)))
                    , ("account_id", text (idText (lineAccount line)))
                    , ("account_code", text (code account))
                    , ("account_name", text (name account))
                    , ("subaccount_id", maybeText (idText <$> lineSubaccount line))
                    , ("subaccount_code", maybeText (subaccountCode <$> subaccount))
                    , ("subaccount_name", maybeText (subaccountName <$> subaccount))
                    , ("side", text (sideCode (lineSide line)))
                    , ("amount_minor", text (moneyMinor amount))
                    , ("currency", text (currencyText amount))
                    , ("description", text (description entry))
                    , ("counterparty_id", maybeText (idText <$> lineCounterparty line))
                    ,
                        ( "counterparty_name"
                        , maybeText (counterpartyName . counterpartyContent <$> counterparty)
                        )
                    , ("due_date", maybeDay (lineDueDate line))
                    , ("memo", maybeText (lineMemo line))
                    , ("resource_id", maybeText (idText <$> lineResource line))
                    , ("origin_kind", text (originKindCode (origin entry)))
                    , ("related_entry_id", maybeText (idText <$> originRelated (origin entry)))
                    , ("reversed_by_id", maybeText (idText <$> reversedBy entry))
                    , ("posting_key", maybeText (postingKeyText <$> postingKey entry))
                    , ("decision_ids", ValueList (map (text . idText) decisions))
                    , ("fact_ids", ValueList (map (text . idText) facts))
                    , ("evidence_ids", ValueList (map (text . idText) evidence))
                    ,
                        ( "decisions"
                        , ValueList
                            ( mapMaybe
                                (\decision -> decisionValue <$> findDecision decision (bookDecisions state))
                                decisions
                            )
                        )
                    ]
                )
        postingKeyText (PostingKey key) = key


entryStatusCode :: EntryStatus -> Text
entryStatusCode = \case
    Draft -> "draft"
    Posted -> "posted"


entryKindCode :: EntryKind -> Text
entryKindCode = \case
    Regular -> "regular"
    Opening -> "opening"
    ClosingAdjustment -> "closing-adjustment"
    Reversal -> "reversal"


sideCode :: Side -> Text
sideCode = \case
    Debit -> "debit"
    Credit -> "credit"


originKindCode :: Origin -> Text
originKindCode = \case
    FromDecisions _ -> "decisions"
    Manual _ -> "manual"
    ReversalOf _ _ -> "reversal"
    CorrectionOf _ _ _ -> "correction"
    AdjustmentOf _ _ -> "adjustment"
    OpeningBalance -> "opening-balance"
    FromRecurrence _ -> "recurrence"
    ScheduledReversalOf _ -> "scheduled-reversal"
    FromAllocation _ _ -> "allocation"


originRelated :: Origin -> Maybe EntryId
originRelated = \case
    ReversalOf entry _ -> Just entry
    CorrectionOf entry _ _ -> Just entry
    AdjustmentOf entry _ -> Just entry
    ScheduledReversalOf entry -> Just entry
    _ -> Nothing


originDecisions :: Origin -> [DecisionId]
originDecisions = \case
    FromDecisions decisions -> toList decisions
    CorrectionOf _ _ decisions -> toList decisions
    AdjustmentOf _ decisions -> toList decisions
    _ -> []


-- | 判断の根拠の事実（判断が記録した版の対象と、対象に挙げた事実）。
originFacts :: BookState -> [DecisionId] -> [Id 'KFact]
originFacts state decisions =
    Set.toList . Set.fromList $
        concat
            [ Map.keys (decisionBasedOn decision)
                <> [fact | RefFact fact <- toList (inputSubjects (decisionInput decision))]
            | decisionId' <- decisions
            , Just decision <- [findDecision decisionId' (bookDecisions state)]
            ]


-- | 仕訳・明細・判断・事実に有効に関連付けられた証憑（原本は含めない）。
originEvidence
    :: Map EntityRef [Evidence.EvidenceId]
    -> JournalEntry
    -> JournalLine
    -> [DecisionId]
    -> [Id 'KFact]
    -> [Evidence.EvidenceId]
originEvidence evidenceBySubject entry line decisions facts =
    Set.toList . Set.fromList $
        concatMap
            (\subject -> Map.findWithDefault [] subject evidenceBySubject)
            subjects
    where
        subjects =
            [ RefJournal (entryId entry)
            , RefLine (LineId (entryId entry) (lineNo line))
            ]
                <> map RefDecision decisions
                <> map RefFact facts


decisionValue :: AccountingDecision -> ExportValue
decisionValue decision =
    ValueObject
        [ ("id", text (idText (decisionId decision)))
        , ("kind", text (decisionKindCode (inputKind input)))
        , ("treatment", text (treatmentCode (inputTreatment input)))
        , ("policy", maybeText (displayPolicyRef <$> decisionPolicy decision))
        , ("reason", text (reasonToText (decisionReason decision)))
        , ("decided_on", text (dayText (inputDecidedOn input)))
        , ("effective_on", text (dayText (inputEffectiveOn input)))
        , ("status", text (decisionStatusCode (decisionStatus decision)))
        ]
    where
        input = decisionInput decision


decisionKindCode :: DecisionKind -> Text
decisionKindCode = \case
    Recognition -> "recognition"
    NonRecognition -> "non-recognition"
    Measurement -> "measurement"
    Decision.Classification -> "classification"
    Estimate -> "estimate"
    Settlement -> "settlement"


treatmentCode :: Treatment -> Text
treatmentCode = \case
    OtherTreatment other -> "other:" <> other
    treatment -> T.toLower (T.pack (show treatment))


decisionStatusCode :: DecisionStatus -> Text
decisionStatusCode = \case
    Decision.Proposed -> "proposed"
    Decision.Confirmed -> "confirmed"
    Decision.Superseded _ _ -> "superseded"
    Decision.Withdrawn _ -> "withdrawn"


-- 財務情報（FR-EXP-003） -----------------------------------------------------

reportColumns :: [Text]
reportColumns =
    [ "report_id"
    , "report_title"
    , "report_kind"
    , "report_status"
    , "range_from"
    , "range_to"
    , "figure_key"
    , "parent_key"
    , "depth"
    , "label"
    , "account_id"
    , "account_code"
    , "amount_minor"
    , "debit_minor"
    , "credit_minor"
    , "currency"
    , "effect_decision_ids"
    ]


reportExport
    :: ExportFormat
    -> ExportScope
    -> Maybe ReportId
    -> BookState
    -> Either ExportError ExportDocument
reportExport format scope specified state = do
    reports <- selectedReports scope specified state
    let
        values = map (reportValue scope state) reports
        rows = concatMap figureRowsOf values
        omissions = case format of
            ExportJson -> []
            _ -> [OmissionFigureContributions]
    pure
        ExportDocument {
            documentKind = "report"
            , documentFormat = format
            , documentTable = case format of
                ExportCsv -> Just (tableOf reportColumns rows)
                _ -> Nothing
            , documentJson = case format of
                ExportJson ->
                    Just (envelope "report" scope omissions [("reports", ValueList values)])
                _ -> Nothing
            , documentText = case format of
                ExportText -> Just (reportText reports values)
                _ -> Nothing
            , documentRows = length rows
            , documentOmissions = omissions
            }
    where
        figureRowsOf = \case
            ValueObject pairs -> case lookup "figures" pairs of
                Just (ValueList figures) -> figures
                _ -> []
            _ -> []


selectedReports
    :: ExportScope -> Maybe ReportId -> BookState -> Either ExportError [FinalizedReport]
selectedReports scope specified state = case specified of
    Just reportId -> case findReport reportId (bookReports state) of
        Nothing -> Left (UnknownExportReport reportId)
        Just report
            | reportInRange scope report -> Right [report]
            | otherwise -> Left (ReportNotInScope reportId)
    Nothing ->
        case filter (reportInRange scope) (allReports (bookReports state)) of
            [] -> Left NoFinalizedReport
            reports -> Right reports


reportInRange :: ExportScope -> FinalizedReport -> Bool
reportInRange scope report = case reportRange (finalizedSpec report) of
    AsOfDay day -> inRange scope day
    During range ->
        all (<= rangeEnd range) (scopeFrom scope)
            && all (rangeStart range <=) (scopeTo scope)


reportKindCode :: ReportKind -> Text
reportKindCode = \case
    TrialBalance -> "trial-balance"
    BalanceSheet -> "balance-sheet"
    IncomeStatement -> "income-statement"


reportStatusCode :: ReportStatus -> Text
reportStatusCode = \case
    Final -> "final"
    Provisional -> "provisional"
    IncludesDrafts -> "includes-drafts"


reportValue :: ExportScope -> BookState -> FinalizedReport -> ExportValue
reportValue scope state report =
    ValueObject
        [ ("id", text (idText (finalizedId report)))
        , ("title", text (reportTitle edition))
        , ("notes", ValueList (map text (reportNotes edition)))
        , ("kind", text (reportKindCode (reportKind spec)))
        , ("status", text (reportStatusCode (statementStatus statement)))
        , ("basis", text (basisCode (reportBasis spec)))
        , ("range", rangeValue (reportRange spec))
        , ("at_tx", text (idText (reportAt spec)))
        , ("specification_version", integer (specificationVersion spec))
        , ("policies", ValueList (map (text . displayPolicyRef) (statementPolicies statement)))
        , ("limitations", ValueList (map text (statementLimitations statement)))
        , ("currency", text (T.show (statementCurrency statement)))
        , ("approved_on", maybeDay (approvedOn report))
        , ("issuances", integer (fromIntegral (length (issuances report))))
        ,
            ( "digest"
            , ValueObject
                [ ("algorithm", text (digestAlgorithm (finalizedDigest report)))
                , ("hex", text (digestHex (finalizedDigest report)))
                ]
            )
        , ("figures", ValueList figures)
        ]
    where
        spec = finalizedSpec report
        statement = finalizedStatement report
        edition = finalizedEdition report
        figures =
            concatMap
                (flattenFigure wantedAccounts state report Nothing 0)
                (statementFigures statement)
        wantedAccounts =
            accountWithDescendants state <$> scopeAccount scope
        basisCode = \case
            PostedOnly -> "posted-only"
            IncludingDrafts -> "including-drafts"
        rangeValue = \case
            AsOfDay day ->
                ValueObject [("as_of", text (dayText day))]
            During range ->
                ValueObject
                    [ ("from", text (dayText (rangeStart range)))
                    , ("to", text (dayText (rangeEnd range)))
                    ]


-- | 表示行を平らにし、科目フィルタでは一致する行とその祖先だけを残す。
flattenFigure
    :: Maybe (Set AccountId)
    -> BookState
    -> FinalizedReport
    -> Maybe Text
    -> Int
    -> Figure
    -> [ExportValue]
flattenFigure wantedAccounts state report parentKey depth figure
    | not wanted = []
    | otherwise = row : children
    where
        children =
            concatMap
                (flattenFigure wantedAccounts state report (Just (figureKey figure)) (depth + 1))
                (figureChildren figure)
        wanted = case wantedAccounts of
            Nothing -> True
            Just accounts ->
                maybe False (`Set.member` accounts) (figureAccount figure)
                    || not (null children)
        (rangeFrom, rangeTo) = case reportRange (finalizedSpec report) of
            AsOfDay day -> (day, day)
            During range -> (rangeStart range, rangeEnd range)
        account = figureAccount figure >>= \accountId' -> findAccount accountId' (bookChart state)
        row =
            ValueObject
                [ ("report_id", text (idText (finalizedId report)))
                , ("report_title", text (reportTitle (finalizedEdition report)))
                , ("report_kind", text (reportKindCode (reportKind (finalizedSpec report))))
                ,
                    ( "report_status"
                    , text (reportStatusCode (statementStatus (finalizedStatement report)))
                    )
                , ("range_from", text (dayText rangeFrom))
                , ("range_to", text (dayText rangeTo))
                , ("figure_key", text (figureKey figure))
                , ("parent_key", maybeText parentKey)
                , ("depth", integer (fromIntegral depth))
                , ("label", text (figureLabel figure))
                , ("account_id", maybeText (idText <$> figureAccount figure))
                , ("account_code", maybeText (code <$> account))
                , ("amount_minor", text (moneyMinor (figureAmount figure)))
                , ("debit_minor", text (moneyMinor (figureDebit figure)))
                , ("credit_minor", text (moneyMinor (figureCredit figure)))
                , ("currency", text (currencyText (figureAmount figure)))
                ,
                    ( "contribution_line_ids"
                    , ValueList
                        [ text (idText entry <> "/" <> T.show line)
                        | (LineId entry line, _) <- figureContributions figure
                        ]
                    )
                ,
                    ( "effect_decision_ids"
                    , ValueList (map (text . idText . fst) (figureEffects figure))
                    )
                ]


-- | テキスト形式：ヘッダ（範囲・状態・方針・制約）と表示行（設計書 10.4）。
reportText :: [FinalizedReport] -> [ExportValue] -> Text
reportText reports values =
    T.unlines (concat (zipWith one reports values))
    where
        one report value =
            [ "report: " <> idText (finalizedId report)
            , "title: " <> oneLine (reportTitle (finalizedEdition report))
            , "kind: " <> reportKindCode (reportKind (finalizedSpec report))
            , "status: " <> reportStatusCode (statementStatus (finalizedStatement report))
            , "range: " <> rangeText (reportRange (finalizedSpec report))
            , ( "policies: "
                    <> T.intercalate
                        ", "
                        (map displayPolicyRef (statementPolicies (finalizedStatement report)))
              )
            , "limitations:"
            ]
                <> map
                    (("  - " <>) . oneLine)
                    (statementLimitations (finalizedStatement report))
                <> map figureLine (figuresOf value)
                <> [""]
        figuresOf = \case
            ValueObject pairs -> case lookup "figures" pairs of
                Just (ValueList figures) -> figures
                _ -> []
            _ -> []
        figureLine figure =
            T.replicate (2 * depthOf figure) " "
                <> oneLine (fieldText "label" figure)
                <> " "
                <> fieldText "amount_minor" figure
                <> " "
                <> fieldText "currency" figure
                <> " (debit "
                <> fieldText "debit_minor" figure
                <> ", credit "
                <> fieldText "credit_minor" figure
                <> ")"
        depthOf figure = case fieldOf "depth" figure of
            Just (ValueInteger depth) -> fromIntegral depth
            _ -> 0
        fieldOf key = \case
            ValueObject pairs -> lookup key pairs
            _ -> Nothing
        fieldText key figure = case fieldOf key figure of
            Just (ValueText value) -> value
            _ -> ""
        rangeText = \case
            AsOfDay day -> dayText day
            During range -> dayText (rangeStart range) <> ".." <> dayText (rangeEnd range)
        oneLine = T.unwords . T.words


-- 追跡情報（FR-EXP-004） -----------------------------------------------------

traceExport :: ExportScope -> Maybe NodeRef -> TraceProjection -> ExportDocument
traceExport scope start projection =
    ExportDocument {
        documentKind = "trace"
        , documentFormat = ExportJson
        , documentTable = Nothing
        , documentJson =
            Just
                ( envelope
                    "trace"
                    scope
                    omissions
                    [("nodes", ValueList nodes), ("edges", ValueList edges)]
                )
        , documentText = Nothing
        , documentRows = length nodes + length edges
        , documentOmissions = omissions
        }
    where
        omissions = [OmissionEvidenceOriginals, OmissionRecordDetails]
        (nodes, edges) = traceValues scope start projection


traceValues :: ExportScope -> Maybe NodeRef -> TraceProjection -> ([ExportValue], [ExportValue])
traceValues scope start projection = (map nodeValue keptNodes, map edgeValue keptEdges)
    where
        allNodes = Map.elems (projectionNodes projection)
        allEdges = projectionEdges projection
        reachable = case start of
            Nothing -> Set.fromList (map summaryRef allNodes)
            Just root -> reachableFrom root allEdges
        rangedEdges =
            [ edge
            | edge <- allEdges
            , edgeFrom edge `Set.member` reachable
            , edgeTo edge `Set.member` reachable
            , rangeWanted (edgeEffectiveOn edge)
            ]
        rangeWanted = case (scopeFrom scope, scopeTo scope) of
            (Nothing, Nothing) -> const True
            _ -> maybe False (inRange scope)
        keptEdges = rangedEdges
        endpoints =
            Set.fromList (concatMap (\edge -> [edgeFrom edge, edgeTo edge]) keptEdges)
        keptNodes =
            [ summary
            | summary <- allNodes
            , summaryRef summary `Set.member` reachable
            , case (scopeFrom scope, scopeTo scope) of
                (Nothing, Nothing) -> True
                _ ->
                    summaryRef summary `Set.member` endpoints
                        || maybe False (inRange scope) (summaryDate summary)
            ]


reachableFrom :: NodeRef -> [Edge] -> Set NodeRef
reachableFrom root edges = go (Set.singleton root) [root]
    where
        neighbours =
            Map.fromListWith
                (<>)
                (concatMap (\edge -> [(edgeFrom edge, [edgeTo edge]), (edgeTo edge, [edgeFrom edge])]) edges)
        go seen [] = seen
        go seen (next : rest) =
            let
                fresh =
                    [ neighbour
                    | neighbour <- Map.findWithDefault [] next neighbours
                    , Set.notMember neighbour seen
                    ]
            in
                go (foldr Set.insert seen fresh) (rest <> fresh)


nodeRefId :: NodeRef -> Text
nodeRefId = \case
    FigureNode (FigureRef report key) -> idText report <> ":" <> key
    EntityNode ref -> case ref of
        RefEvidence i -> idText i
        RefObservation i -> idText i
        RefFact i -> idText i
        RefPolicy policy -> displayPolicyRef policy
        RefAssessment i -> idText i
        RefDecision i -> idText i
        RefJournal i -> idText i
        RefLine (LineId entry line) -> idText entry <> "/" <> T.show line
        RefClearing i -> idText i
        RefReconciliation i -> idText i
        RefResource i -> idText i
        RefImport i -> idText i
        RefAccount i -> idText i
        RefClose i -> idText i
        RefReport i -> idText i
        RefOffice i -> idText i
        RefCounterparty i -> idText i
        RefSubaccount i -> idText i


nodeRefDisplay :: NodeRef -> Text
nodeRefDisplay = \case
    FigureNode (FigureRef report key) -> displayId report <> ":" <> key
    EntityNode ref -> displayRef ref


nodeKindCode :: NodeKind -> Text
nodeKindCode = \case
    EvidenceNode -> "evidence"
    ObservationNode -> "observation"
    FactNode -> "fact"
    PolicyNode -> "policy"
    AssessmentNode -> "assessment"
    DecisionNode -> "decision"
    JournalNode -> "journal"
    LineNode -> "line"
    ClearingNode -> "clearing"
    ReconciliationNode -> "reconciliation"
    ResourceNode -> "resource"
    ImportNode -> "import"
    AccountNode -> "account"
    CloseNode -> "close"
    ReportNode -> "report"
    FigureNodeKind -> "figure"
    OfficeNode -> "office"
    CounterpartyNode -> "counterparty"
    SubaccountNode -> "subaccount"


relationCode :: RelationKind -> Text
relationCode = \case
    EvidencedBy -> "evidenced-by"
    ObservedFrom -> "observed-from"
    Identifies -> "identifies"
    DuplicateOf -> "duplicate-of"
    DerivedFrom -> "derived-from"
    Recognizes -> "recognizes"
    Measures -> "measures"
    Settles -> "settles"
    Returns -> "returns"
    Refunds -> "refunds"
    RelatedTo -> "related-to"
    Modifies -> "modifies"
    Allocates -> "allocates"
    Clears -> "clears"
    ReconcilesWith -> "reconciles-with"
    Reverses -> "reverses"
    Corrects -> "corrects"
    Supersedes -> "supersedes"
    ContributesTo -> "contributes-to"
    AppliesPolicy -> "applies-policy"
    BelongsTo -> "belongs-to"
    PostsTo -> "posts-to"


nodeValue :: NodeSummary -> ExportValue
nodeValue summary =
    ValueObject
        [ ("id", text (nodeRefId (summaryRef summary)))
        , ("display_id", text (nodeRefDisplay (summaryRef summary)))
        , ("kind", text (nodeKindCode (summaryKind summary)))
        , ("label", text (summaryLabel summary))
        , ("amount_minor", maybeText (moneyMinor <$> summaryAmount summary))
        , ("currency", maybeText (currencyText <$> summaryAmount summary))
        , ("date", maybeDay (summaryDate summary))
        , ("status", nodeStatusValue (summaryStatus summary))
        , ("recorded_tx", maybeText (idText . txRefId <$> summaryRecordedIn summary))
        , ("gaps", ValueList (map gapValue (summaryGaps summary)))
        ]


nodeStatusValue :: NodeStatus -> ExportValue
nodeStatusValue = \case
    NodeActive -> status "active" []
    NodeDraft -> status "draft" []
    NodePosted -> status "posted" []
    NodeCancelled reason -> status "cancelled" [("reason", text (reasonToText reason))]
    NodeSuperseded by reason ->
        status
            "superseded"
            [ ("superseded_by", text (nodeRefId by))
            , ("reason", maybeText (reasonToText <$> reason))
            ]
    NodeWithdrawn reason -> status "withdrawn" [("reason", text (reasonToText reason))]
    NodeRetracted reason -> status "retracted" [("reason", text (reasonToText reason))]
    NodeReopened reason -> status "reopened" [("reason", text (reasonToText reason))]
    NodeInactive reason -> status "inactive" [("reason", text (reasonToText reason))]
    NodeMissing -> status "missing" []
    where
        status code' fields = ValueObject (("code", text code') : fields)


gapValue :: Gap -> ExportValue
gapValue = \case
    NoDecision -> gap "no-decision" []
    NoFact -> gap "no-fact" []
    NoPolicy -> gap "no-policy" []
    NoCalculation -> gap "no-calculation" []
    EvidenceMissing -> gap "evidence-missing" []
    EvidenceWaived kind reason ->
        gap
            "evidence-waived"
            [ ("waiver_kind", text (T.pack (show kind)))
            , ("reason", text (reasonToText reason))
            ]
    EvidenceFileMissing -> gap "evidence-file-missing" []
    EvidenceFileAltered -> gap "evidence-file-altered" []
    EvidenceNotChecked -> gap "evidence-not-checked" []
    DanglingReferenceGap ref -> gap "dangling-reference" [("reference", text (nodeRefId ref))]
    TxUnknown -> gap "tx-unknown" []
    UnexplainedAmount amount ->
        gap
            "unexplained-amount"
            [ ("amount_minor", text (moneyMinor amount))
            , ("currency", text (currencyText amount))
            ]
    where
        gap code' fields = ValueObject (("code", text code') : fields)


edgeValue :: Edge -> ExportValue
edgeValue edge =
    ValueObject
        [ ("relation", text (relationCode (edgeRelation edge)))
        , ("from", text (nodeRefId (edgeFrom edge)))
        , ("to", text (nodeRefId (edgeTo edge)))
        , ("amount_minor", maybeText (moneyMinor <$> edgeAmount edge))
        , ("currency", maybeText (currencyText <$> edgeAmount edge))
        , ("effective_on", maybeDay (edgeEffectiveOn edge))
        , ("reason", maybeText (reasonToText <$> edgeReason edge))
        , ("recorded_tx", maybeText (idText . txRefId <$> edgeRecordedIn edge))
        , ("ended_tx", maybeText (idText . txRefId <$> edgeEndedIn edge))
        , ("ended_reason", maybeText (reasonToText <$> edgeEndedReason edge))
        , ("active", ValueBool (edgeActive edge))
        ]


-- 帳簿全体（FR-EXP-001） -----------------------------------------------------

allExport :: ExportScope -> BookState -> TraceProjection -> Either ExportError ExportDocument
allExport scope state projection = do
    journal <- journalRows scope state
    let
        reports =
            map
                (reportValue scope state)
                (filter (reportInRange scope) (allReports (bookReports state)))
        (nodes, edges) = traceValues scope Nothing projection
        omissions = [OmissionEvidenceOriginals, OmissionOtherAggregates, OmissionRecordDetails]
    pure
        ExportDocument {
            documentKind = "all"
            , documentFormat = ExportJson
            , documentTable = Nothing
            , documentJson =
                Just
                    ( envelope
                        "all"
                        scope
                        omissions
                        [ ("book", bookValue state)
                        , ("journal", ValueList journal)
                        , ("accounts", ValueList (map accountValue accounts))
                        , ("counterparties", ValueList (map counterpartyValue counterparties))
                        , ("offices", ValueList (map officeValue offices))
                        , ("reports", ValueList reports)
                        , ("evidence", ValueList (map evidenceValue evidence))
                        ,
                            ( "trace"
                            , ValueObject
                                [("nodes", ValueList nodes), ("edges", ValueList edges)]
                            )
                        ]
                    )
            , documentText = Nothing
            , documentRows = length journal
            , documentOmissions = omissions
            }
    where
        accounts = sortOn code (findAllAccounts (bookChart state))
        counterparties = findAllCounterparties (bookCounterparties state)
        offices = findAllOffices (bookOffices state)
        evidence = findAllEvidence (bookEvidence state)


bookValue :: BookState -> ExportValue
bookValue state = case bookIdentity state of
    Nothing -> ValueNull
    Just book ->
        let
            contents = bookContents book
            Entity entityName entityKind = accountingEntity contents
        in
            ValueObject
                [ ("id", text (idText (bookId book)))
                , ("name", text (bookName contents))
                , ("entity_name", text entityName)
                , ("entity_kind", text (T.pack (show entityKind)))
                , ("currency", text (T.show (functionalCurrency contents)))
                , ("time_zone", text (displayTimeZone contents))
                ]


accountValue :: Account -> ExportValue
accountValue account =
    ValueObject
        [ ("id", text (idText (accountId account)))
        , ("code", text (code account))
        , ("name", text (name account))
        , ("type", text (T.toLower (T.pack (show (accountType account)))))
        , ("parent_id", maybeText (idText <$> parent account))
        , ("postable", ValueBool (postable account))
        , ("contra", ValueBool (contra account))
        , ("open_item", ValueBool (openItem account))
        , ("reconcilable", ValueBool (reconcilable account))
        , ("status", text (accountStatusCode (status account)))
        , ("subaccount_requirement", text (T.toLower (T.pack (show (subaccountRequirement account)))))
        ,
            ( "subaccounts"
            , ValueList
                [ ValueObject
                    [ ("id", text (idText (subaccountId sub)))
                    , ("code", text (subaccountCode sub))
                    , ("name", text (subaccountName sub))
                    , ("status", text (accountStatusCode (subaccountStatus sub)))
                    ]
                | sub <- Map.elems (subaccountsOf account)
                ]
            )
        ]
    where
        accountStatusCode = \case
            Account.Active -> "active"
            Account.Inactive _ -> "inactive"


counterpartyValue :: Counterparty.Counterparty -> ExportValue
counterpartyValue counterparty =
    ValueObject
        [ ("id", text (idText (counterpartyId counterparty)))
        , ("name", text (counterpartyName contents))
        , ("kana", maybeText (counterpartyKana contents))
        ,
            ( "registration_number"
            , maybeText (registrationNumberText <$> counterpartyRegistration contents)
            )
        ,
            ( "roles"
            , ValueList
                (map (text . T.toLower . T.pack . show) (toList (counterpartyRoles contents)))
            )
        , ("status", text statusCode)
        ]
    where
        contents = counterpartyContent counterparty
        statusCode = case counterpartyStatus counterparty of
            Counterparty.Active -> "active"
            Counterparty.Inactive _ -> "inactive"


officeValue :: Office.Office -> ExportValue
officeValue office =
    ValueObject
        [ ("id", text (idText (officeId office)))
        , ("name", text (officeName (officeContent office)))
        , ("opened_on", text (dayText (openedOn (officeContent office))))
        , ("closed_on", maybeDay (closedOn office))
        , ("primary", ValueBool (isPrimary office))
        ]


-- | 証憑のメタデータだけ。原本・所在・取得元は出さない。
evidenceValue :: Evidence -> ExportValue
evidenceValue evidence =
    ValueObject
        [ ("id", text (idText (evidenceId evidence)))
        , ("kind", text (documentKindCode (evidenceKind evidence)))
        , ("status", text statusCode)
        , ("counterparty_id", maybeText (idText <$> evidenceCounterparty evidence))
        , ("artifact_id", text (idText (artifactId artifact)))
        , ("original_name", text (artifactOriginalName artifact))
        , ("media_type", text (artifactMediaType artifact))
        , ("size_bytes", integer (artifactSize artifact))
        ,
            ( "hash"
            , ValueObject
                [ ("algorithm", text (digestAlgorithm (contentHash evidence)))
                , ("hex", text (digestHex (contentHash evidence)))
                ]
            )
        , ("transaction_date", readingValue dayText (readField dfTransactionDate evidence))
        ,
            ( "amount_minor"
            , readingValue moneyMinor (readField dfAmount evidence)
            )
        ,
            ( "counterparty_name"
            , readingValue id (readField dfCounterpartyName evidence)
            )
        ]
    where
        artifact = originalArtifact evidence
        statusCode = case evidenceStatus evidence of
            Evidence.Current -> "current"
            Evidence.Superseded _ _ -> "superseded"
            Evidence.Withdrawn _ -> "withdrawn"
        readingValue render = \case
            ConfirmedValue value ->
                ValueObject
                    [("value", text (render value)), ("confirmation", text "confirmed")]
            UnconfirmedValue value ->
                ValueObject
                    [("value", text (render value)), ("confirmation", text "unconfirmed")]
            NotRecorded -> ValueNull


documentKindCode :: DocumentKind -> Text
documentKindCode = \case
    Invoice -> "invoice"
    Receipt -> "receipt"
    CreditNote -> "credit-note"
    DebitNote -> "debit-note"
    DeliveryNote -> "delivery-note"
    Contract -> "contract"
    PurchaseOrder -> "purchase-order"
    BankStatement -> "bank-statement"
    CardStatement -> "card-statement"
    PaymentNotice -> "payment-notice"
    OtherBusinessDocument other -> "other:" <> other


-- 完全な税務調査向けの出力（FR-INS-005、T15-01） -----------------------------
--
-- 最小版（`owl compliance export` の電子取引データ一覧と原本）を置き換えず、
-- 同じ出力先に区画を足す（設計書 6.20.8）。ここでは会計記録・税務上の判断・
-- 法定保存の評価・訂正の履歴・監査の証跡を一つの文書にまとめ、原本そのものは
-- 含めない（欠落として明示し、原本は compliance export の一式で渡す）。
-- 判定は規則の版・出典・確認状態を添え、専門家の保証や税務当局の認定のように
-- 表現しない（FR-RUL-006）。要確認の項目は隠さず `needs_review` に並べる。

inspectionExport
    :: ExportFormat -> ExportScope -> BookState -> TraceProjection -> Either ExportError ExportDocument
inspectionExport format scope state projection = do
    refusePartialScope scope
    journal <- journalRows scope state
    case format of
        ExportJson -> pure (document journal)
        ExportText -> pure (document journal) {documentJson = Nothing, documentText = Just (summary journal)}
        other -> Left (UnsupportedExportFormat other)
    where
        omissions = [OmissionEvidenceOriginals]
        decisions = sortOn decisionId (allDecisions (bookDecisions state))
        (nodes, edges) = traceValues scope Nothing projection
        reviews = needsReviewItems scope state
        sections journal =
            [ ("book", bookValue state)
            , ("journal", ValueList journal)
            , ("accounts", ValueList (map accountValue accounts))
            , ("counterparties", ValueList (map counterpartyValue counterparties))
            , ("offices", ValueList (map officeValue offices))
            , ("reports", ValueList reports)
            , ("evidence", ValueList (map evidenceValue evidence))
            , ("decisions", ValueList (map decisionDetailValue decisions))
            , ("tax", taxValue state)
            , ("preservation", preservationValue state)
            , ("taxpayer", taxpayerValue state)
            , ("legal_rules", ValueList (map legalRuleValue adoptedRules))
            , ("corrections", correctionsValue scope state)
            ,
                ( "audit_trail"
                , ValueObject [("nodes", ValueList nodes), ("edges", ValueList edges)]
                )
            , ("needs_review", ValueList reviews)
            , ("notices", ValueList (map text inspectionNotices))
            ]
        document journal =
            ExportDocument {
                documentKind = "inspection"
                , documentFormat = format
                , documentTable = Nothing
                , documentJson = Just (envelope "inspection" scope omissions (sections journal))
                , documentText = Nothing
                , documentRows = length journal
                , documentOmissions = omissions
                }
        summary journal =
            T.unlines $
                [ "inspection: complete export for a tax inspection (FR-INS-005)"
                , "journal_lines: " <> T.show (length journal)
                , "decisions: " <> T.show (length decisions)
                , "evidence: " <> T.show (length evidence)
                , "tax_assessments: " <> T.show (length (allTaxAssessments (bookTax state)))
                , "compliance_assessments: "
                    <> T.show (length (allComplianceAssessments (bookPreservation state)))
                , "corrections: " <> T.show (length (correctionEntries scope state))
                , "audit_nodes: " <> T.show (length nodes)
                , "audit_edges: " <> T.show (length edges)
                , "needs_review:"
                ]
                    <> map (("  - " <>) . reviewLine) reviews
                    <> map ("notice: " <>) inspectionNotices
        reviewLine value = case value of
            ValueObject pairs ->
                T.intercalate
                    " "
                    [ fromMaybe "" (textOf "kind" pairs)
                    , fromMaybe "" (textOf "id" pairs)
                    , fromMaybe "" (textOf "reason" pairs)
                    ]
            _ -> ""
        textOf key pairs = case lookup key pairs of
            Just (ValueText value) -> Just value
            _ -> Nothing
        accounts = sortOn code (findAllAccounts (bookChart state))
        counterparties = findAllCounterparties (bookCounterparties state)
        offices = findAllOffices (bookOffices state)
        evidence = findAllEvidence (bookEvidence state)
        reports =
            map
                (reportValue scope state)
                (filter (reportInRange scope) (allReports (bookReports state)))
        adoptedRules =
            sortOn
                (\rule -> (ruleIdText (ruleId rule), ruleVersionNumber (ruleVersion rule)))
                (concatMap ruleSetRules (adoptedRuleSets (bookLegalRules state)))


inspectionNotices :: [Text]
inspectionNotices =
    [ "not-an-expert-guarantee"
    , "not-a-tax-authority-certification"
    , "originals-are-in-the-compliance-export-folder"
    ]


{- | 完全な出力・hledger・専門家向け資料では、科目・取引先の部分フィルタを受けない。
部分だけを出すと貸借や全体像が崩れるため、黙って無視せず拒否する。
-}
refusePartialScope :: ExportScope -> Either ExportError ()
refusePartialScope scope
    | isJust (scopeAccount scope) || isJust (scopeCounterparty scope) =
        Left UnsupportedExportScope
    | otherwise = Right ()


decisionDetailValue :: AccountingDecision -> ExportValue
decisionDetailValue decision =
    ValueObject
        [ ("id", text (idText (decisionId decision)))
        , ("kind", text (decisionKindCode (inputKind input)))
        , ("treatment", text (treatmentCode (inputTreatment input)))
        , ("policy", maybeText (displayPolicyRef <$> decisionPolicy decision))
        , ("reason", text (reasonToText (decisionReason decision)))
        , ("decided_on", text (dayText (inputDecidedOn input)))
        , ("effective_on", text (dayText (inputEffectiveOn input)))
        , ("status", decisionStatusValue (decisionStatus decision))
        , ("actor", text (actorNameText (inputActor input)))
        , ("manual", ValueBool (inputManual input))
        , ("subjects", ValueList (map (text . nodeRefId . EntityNode) (toList (inputSubjects input))))
        ,
            ( "based_on"
            , ValueList
                [ ValueObject
                    [("fact_id", text (idText fact)), ("revision", integer revision)]
                | (fact, revision) <- Map.toList (decisionBasedOn decision)
                ]
            )
        ,
            ( "basis_facts"
            , ValueList
                [ ValueObject [("name", text key), ("value", text value)]
                | (key, value) <- inputBasisFacts input
                ]
            )
        , ("calculation", maybe ValueNull calculationValue (inputCalculation input))
        ]
    where
        input = decisionInput decision


decisionStatusValue :: DecisionStatus -> ExportValue
decisionStatusValue = \case
    Decision.Proposed -> statusObject "proposed" []
    Decision.Confirmed -> statusObject "confirmed" []
    Decision.Superseded by reason ->
        statusObject
            "superseded"
            [("superseded_by", text (idText by)), ("reason", text (reasonToText reason))]
    Decision.Withdrawn reason ->
        statusObject "withdrawn" [("reason", text (reasonToText reason))]


statusObject :: Text -> [(Text, ExportValue)] -> ExportValue
statusObject code' fields = ValueObject (("code", text code') : fields)


calculationValue :: Calculation -> ExportValue
calculationValue calculation =
    ValueObject
        [ ("method", text (calculationMethod calculation))
        ,
            ( "inputs"
            , ValueList
                [ ValueObject [("name", text key), ("value", text (rationalText value))]
                | (key, value) <- calculationInputs calculation
                ]
            )
        , ("steps", ValueList (map text (calculationSteps calculation)))
        , ("result_minor", text (moneyMinor (calculationResult calculation)))
        , ("currency", text (currencyText (calculationResult calculation)))
        , ("rounding", maybe ValueNull roundingValue (calculationRounding calculation))
        ]


roundingValue :: RoundingResult -> ExportValue
roundingValue rounding =
    ValueObject
        [ ("exact", text (rationalText (exact rounding)))
        , ("rounded_minor", text (T.show (rounded rounding)))
        , ("method", text (T.pack (show (method rounding))))
        ]


rationalText :: Rational -> Text
rationalText value =
    T.show (numerator value) <> "/" <> T.show (denominator value)


legalRuleRefValue :: LegalRuleRef -> ExportValue
legalRuleRefValue (LegalRuleRef rule version reviewStatus) =
    ValueObject
        [ ("rule_id", text (ruleIdText rule))
        , ("version", integer (fromIntegral (ruleVersionNumber version)))
        , ("review_status", text (reviewStatusCode reviewStatus))
        ]


reviewStatusCode :: ReviewStatus -> Text
reviewStatusCode = \case
    LegalRule.Draft -> "draft-needs-review"
    PrimarySourceChecked -> "primary-source-checked"


legalRuleValue :: LegalRule -> ExportValue
legalRuleValue rule =
    ValueObject
        [ ("rule_id", text (ruleIdText (ruleId rule)))
        , ("version", integer (fromIntegral (ruleVersionNumber (ruleVersion rule))))
        , ("review_status", text (reviewStatusCode (review rule)))
        , ("effective_from", text (dayText (appliesFrom (effective rule))))
        , ("effective_until", maybeDay (appliesUntil (effective rule)))
        ,
            ( "source"
            , ValueObject
                [ ("authority", text (authority (source rule)))
                , ("title", text (title (source rule)))
                , ("url", text (url (source rule)))
                , ("published_on", text (dayText (publishedOn (source rule))))
                , ("provision", text (provision (source rule)))
                , ("verified_on", maybeDay (verifiedOn (source rule)))
                ]
            )
        ]


taxValue :: BookState -> ExportValue
taxValue state =
    ValueObject
        [ ("assessments", ValueList (map taxAssessmentValue assessments))
        , ("registration_checks", ValueList (map registrationCheckValue checks))
        ]
    where
        assessments = sortOn taxAssessmentId (allTaxAssessments (bookTax state))
        checks = allRegistrationChecks (bookTax state)


taxAssessmentValue :: TaxAssessment -> ExportValue
taxAssessmentValue assessment =
    ValueObject
        [ ("id", text (idText (taxAssessmentId assessment)))
        , ("subject", text (nodeRefId (EntityNode (taxSubject input))))
        , ("tax_period", text (taxPeriodText (taxPeriod input)))
        , ("category", text (taxCategoryCode (taxCategory input)))
        , ("rate", maybeText (rationalText <$> taxRate input))
        , ("taxable_amount_minor", maybeText (moneyMinor <$> taxableAmount input))
        , ("tax_amount_minor", maybeText (moneyMinor <$> taxAmount input))
        , ("currency", text "JPY")
        , ("evidence_ids", ValueList (map (text . idText) (taxEvidence input)))
        , ("counterparty_id", maybeText (idText <$> taxCounterparty input))
        , ("transaction_day", maybeDay (taxTransactionDay input))
        , ("basis", taxBasisValue (taxAssessmentBasis assessment))
        , ("deduction", deductionValue (taxAssessmentDeduction assessment))
        ,
            ( "deduction_rules"
            , ValueList (map legalRuleRefValue (taxAssessmentDeductionRules assessment))
            )
        ,
            ( "registration_standing"
            , maybeText (registrationStandingCode <$> taxAssessmentRegistration assessment)
            )
        , ("rule_set_version", text (ruleSetVersionText (taxAssessmentRules assessment)))
        , ("evaluated_at", text (T.show (taxAssessmentEvaluatedAt assessment)))
        , ("status", taxStatusValue (taxAssessmentStatus assessment))
        , ("needs_review", ValueBool (needsReview assessment))
        , ("rounding", maybe ValueNull roundingValue (taxAssessmentCalculation assessment))
        ]
    where
        input = taxAssessmentInput assessment


taxCategoryCode :: TaxCategory -> Text
taxCategoryCode = \case
    Taxable -> "taxable"
    NonTaxable -> "non-taxable"
    NotSubjectToTax -> "not-subject-to-tax"
    ExportExempt -> "export-exempt"


taxBasisValue :: TaxBasis -> ExportValue
taxBasisValue = \case
    RuleBasis ref -> statusObject "rule" [("rule", legalRuleRefValue ref)]
    NoRuleBasis gap -> statusObject "no-rule-needs-review" [("gap", text (T.pack (show gap)))]


deductionValue :: DeductionEligibility -> ExportValue
deductionValue = \case
    DeductionNotEvaluated -> statusObject "not-evaluated" []
    DeductionEligible amount ->
        statusObject "eligible" [("amount_minor", text (moneyMinor amount))]
    DeductionPartial ratio amount ->
        statusObject
            "partial-transitional"
            [ ("ratio", text (rationalText ratio))
            , ("amount_minor", text (moneyMinor amount))
            ]
    DeductionNotEligible -> statusObject "not-eligible" []
    DeductionNeedsReview reasons ->
        statusObject "needs-review" [("reasons", ValueList (map text reasons))]
    DeductionNotApplicable -> statusObject "not-applicable" []


registrationStandingCode :: RegistrationStanding -> Text
registrationStandingCode = \case
    StandingUnknown -> "unknown"
    StandingRegistered -> "registered"
    StandingNotRegistered -> "not-registered"


taxStatusValue :: TaxAssessmentStatus -> ExportValue
taxStatusValue = \case
    CurrentAssessment -> statusObject "current" []
    Superseded by reason ->
        statusObject
            "superseded"
            [("superseded_by", text (idText by)), ("reason", text (reasonToText reason))]


registrationCheckValue :: RegistrationCheck -> ExportValue
registrationCheckValue check =
    ValueObject
        [ ("id", text (idText (checkId check)))
        , ("counterparty_id", text (idText (checkCounterparty check)))
        , ("registration_number", text (checkNumber check))
        , ("format_valid", ValueBool (checkFormatValid check))
        , ("status", registrationStatusValue (checkStatus check))
        , ("checked_at", text (T.show (checkCheckedAt check)))
        , ("source", text (checkSource check))
        ]


registrationStatusValue :: RegistrationStatus -> ExportValue
registrationStatusValue = \case
    RegistrationUnknown -> statusObject "unknown" []
    RegistrationActive from untilDay ->
        statusObject
            "active"
            [("from", text (dayText from)), ("until", maybeDay untilDay)]
    RegistrationInactive -> statusObject "inactive" []


preservationValue :: BookState -> ExportValue
preservationValue state =
    ValueObject
        [ ("classifications", ValueList (map classificationValue classifications))
        , ("obligations", ValueList (map obligationValue obligations))
        , ("records", ValueList (map preservationRecordValue records))
        , ("declarations", ValueList (map declarationValue declarations))
        , ("assessments", ValueList (map complianceValue assessments))
        ]
    where
        preservation = bookPreservation state
        classifications = allClassifications preservation
        obligations = allObligations preservation
        records = allPreservationRecords preservation
        declarations = allDeclarations preservation
        assessments = allComplianceAssessments preservation


classificationValue :: (Id 'KEvidence, [Classification]) -> ExportValue
classificationValue (evidence, history) =
    ValueObject
        [ ("evidence_id", text (idText evidence))
        ,
            ( "history"
            , ValueList
                [ ValueObject
                    [ ("profile", text (T.pack (show (classifiedProfile item))))
                    , ("basis", text (T.pack (show (classificationBasis item))))
                    ]
                | item <- history
                ]
            )
        ]


obligationValue :: PreservationObligation -> ExportValue
obligationValue obligation =
    ValueObject
        [ ("id", text (idText (obligationId obligation)))
        , ("evidence_id", text (idText (obligationEvidence obligation)))
        , ("tax_period", text (taxPeriodText (obligationPeriod obligation)))
        , ("category", text (T.pack (show (obligationCategory (obligationInput obligation)))))
        , ("base_day", maybeDay (obligationBaseDay (obligationInput obligation)))
        ,
            ( "status"
            , case obligationStatus obligation of
                ActiveObligation -> statusObject "active" []
                Released reason refs ->
                    statusObject
                        "released"
                        [ ("reason", text (reasonToText reason))
                        , ("rules", ValueList (map legalRuleRefValue refs))
                        ]
            )
        ,
            ( "retention_history"
            , ValueList (map retentionRecordValue (toList (obligationRetention obligation)))
            )
        ]


retentionRecordValue :: RetentionRecord -> ExportValue
retentionRecordValue record =
    ValueObject
        [ ("rule_set_version", text (ruleSetVersionText (recordedRuleSet record)))
        , ("reason", maybeText (reasonToText <$> recordedReason record))
        ,
            ( "components"
            , ValueList
                [ ValueObject
                    [ ("from", text (dayText (componentStart component)))
                    , ("until", text (dayText (componentUntil component)))
                    , ("basis", legalRuleRefValue (componentBasis component))
                    ]
                | component <- retentionComponents (recordedResult record)
                ]
            )
        ,
            ( "gaps"
            , ValueList (map (text . T.pack . show) (retentionGaps (recordedResult record)))
            )
        ]


preservationRecordValue :: PreservationRecord -> ExportValue
preservationRecordValue record =
    ValueObject
        [ ("id", text (idText (recordId record)))
        , ("evidence_id", text (idText (recordEvidence record)))
        , ("obligation_id", maybeText (idText <$> recordObligation record))
        , ("measure", text (T.pack (show (recordMeasure record))))
        , ("performed_at", text (T.show (recordPerformedAt record)))
        , ("performed_by", text (actorNameText (recordPerformedBy record)))
        , ("detail", text (recordDetail record))
        , ("location_id", maybeText (idText <$> recordLocation record))
        ]


declarationValue :: (TaxPeriodId, [PracticeDeclaration]) -> ExportValue
declarationValue (period, history) =
    ValueObject
        [ ("tax_period", text (taxPeriodText period))
        ,
            ( "history"
            , ValueList
                [ ValueObject
                    [ ("arrangement", text (T.pack (show (declaredArrangement item))))
                    ,
                        ( "answers"
                        , ValueList
                            [ ValueObject
                                [ ("condition", text condition)
                                , ("answer", ValueBool answer)
                                ]
                            | (Condition condition, answer) <- Map.toList (declaredAnswers item)
                            ]
                        )
                    ]
                | item <- history
                ]
            )
        ]


complianceValue :: ComplianceAssessment -> ExportValue
complianceValue assessment =
    ValueObject
        [ ("id", text (idText (complianceId assessment)))
        , ("evidence_id", text (idText (complianceEvidence assessment)))
        , ("result", text (complianceResultCode (complianceResult assessment)))
        , ("rules", ValueList (map legalRuleRefValue (complianceRules assessment)))
        ,
            ( "rule_set_version"
            , maybeText (ruleSetVersionText <$> complianceRuleSet assessment)
            )
        , ("findings", ValueList (map (text . T.pack . show) (complianceFindings assessment)))
        , ("evaluated_at", text (T.show (complianceEvaluatedAt assessment)))
        , ("supersedes", maybeText (idText <$> complianceSupersedes assessment))
        ]


complianceResultCode :: ComplianceResult -> Text
complianceResultCode = \case
    Compliant -> "compliant"
    PartiallyCompliant -> "partially-compliant"
    NonCompliant -> "non-compliant"
    NotApplicable -> "not-applicable"
    NeedsReview -> "needs-review"
    NotEvaluated -> "not-evaluated"


taxpayerValue :: BookState -> ExportValue
taxpayerValue state = case findTaxpayer (bookTaxpayer state) of
    Nothing -> ValueNull
    Just taxpayer ->
        ValueObject
            [ ("id", text (idText (taxpayerId taxpayer)))
            , ("legal_name", text (legalName (taxpayerContent taxpayer)))
            , ("business_name", maybeText (businessName (taxpayerContent taxpayer)))
            ,
                ( "profiles"
                , ValueList
                    [ profileHistoryValue taxpayer profile
                    | profile <- sortOn profilePeriod (currentProfiles taxpayer)
                    ]
                )
            ]


profileHistoryValue :: Taxpayer -> PeriodProfile -> ExportValue
profileHistoryValue taxpayer profile =
    ValueObject
        [ ("tax_period", text (taxPeriodText (profilePeriod profile)))
        ,
            ( "history"
            , ValueList
                [ ValueObject
                    [ ("profile", profileValue (recordedProfile record))
                    , ("correction_reason", maybeText (reasonToText <$> recordedCorrection record))
                    ]
                | record <- profileHistory (profilePeriod profile) taxpayer
                ]
            )
        ,
            ( "methods"
            , ValueList
                [ ValueObject
                    [ ("method", text (T.pack (show (selectedMethod (methodSelection method)))))
                    , ("eligibility", text (T.pack (show (methodEligibility method))))
                    , ("rule_set_version", text (ruleSetVersionText (methodRules method)))
                    ]
                | method <- methodHistory (profilePeriod profile) taxpayer
                ]
            )
        ]


profileValue :: PeriodProfile -> ExportValue
profileValue profile =
    ValueObject
        [ ("from", text (dayText (rangeStart (profileRange profile))))
        , ("to", text (dayText (rangeEnd (profileRange profile))))
        , ("taxpayer_type", text (T.pack (show (profileTaxpayerType profile))))
        , ("filing", text (T.pack (show (profileFiling profile))))
        , ("consumption_tax", text (T.pack (show (profileConsumptionTax profile))))
        ,
            ( "invoice_registration"
            , case profileInvoice profile of
                Registered number day ->
                    statusObject
                        "registered"
                        [ ("number", text (registrationNumberText number))
                        , ("registered_on", text (dayText day))
                        ]
                NotRegistered -> statusObject "not-registered" []
            )
        , ("rule_set_version", text (ruleSetVersionText (profileRules profile)))
        , ("base_taxable_sales_minor", maybeText (moneyMinor <$> profileBaseTaxableSales profile))
        , ("base_sales_minor", maybeText (moneyMinor <$> profileBaseSales profile))
        ]


-- | 訂正・取消の履歴：反対仕訳・訂正・調整の由来と、取り消された仕訳、置き換えられた判断。
correctionEntries :: ExportScope -> BookState -> [JournalEntry]
correctionEntries scope state =
    sortOn
        (\entry -> (accountingDate entry, entryId entry))
        [ entry
        | entry <- findPostedEntries ledger <> findDraftEntries ledger
        , inRange scope (accountingDate entry)
        , isCorrection entry
        ]
    where
        ledger = bookLedger state
        isCorrection entry =
            isJust (reversedBy entry)
                || case origin entry of
                    ReversalOf _ _ -> True
                    CorrectionOf _ _ _ -> True
                    AdjustmentOf _ _ -> True
                    _ -> False


correctionsValue :: ExportScope -> BookState -> ExportValue
correctionsValue scope state =
    ValueObject
        [
            ( "entries"
            , ValueList
                [ ValueObject
                    [ ("journal_id", text (idText (entryId entry)))
                    , ("accounting_date", text (dayText (accountingDate entry)))
                    , ("origin_kind", text (originKindCode (origin entry)))
                    , ("related_entry_id", maybeText (idText <$> originRelated (origin entry)))
                    , ("reversed_by_id", maybeText (idText <$> reversedBy entry))
                    , ("reason", maybeText (reasonToText <$> originReason (origin entry)))
                    ]
                | entry <- correctionEntries scope state
                ]
            )
        ,
            ( "decisions"
            , ValueList
                [ decisionDetailValue decision
                | decision <- allDecisions (bookDecisions state)
                , case decisionStatus decision of
                    Decision.Superseded _ _ -> True
                    Decision.Withdrawn _ -> True
                    _ -> False
                ]
            )
        ]
    where
        originReason = \case
            ReversalOf _ reason -> Just reason
            CorrectionOf _ reason _ -> Just reason
            AdjustmentOf _ _ -> Nothing
            Manual reason -> Just reason
            _ -> Nothing


-- | 要確認のまま残っている項目（隠さない）。専門家向け資料でも先頭に並べる。
needsReviewItems :: ExportScope -> BookState -> [ExportValue]
needsReviewItems scope state =
    taxReviews <> complianceReviews <> draftReviews <> evidenceReviews <> ruleReviews
    where
        item kind identifier reason =
            ValueObject
                [ ("kind", text kind)
                , ("id", text identifier)
                , ("reason", text reason)
                ]
        taxReviews =
            [ item "tax-assessment" (idText (taxAssessmentId assessment)) "needs-review"
            | assessment <- allTaxAssessments (bookTax state)
            , needsReview assessment
            ]
        complianceReviews =
            [ item
                "compliance-assessment"
                (idText (complianceId assessment))
                (complianceResultCode (complianceResult assessment))
            | assessment <- allComplianceAssessments (bookPreservation state)
            , complianceResult assessment `elem` [NeedsReview, NotEvaluated, PartiallyCompliant, NonCompliant]
            ]
        draftReviews =
            [ item "draft-journal" (idText (entryId entry)) "draft-not-posted"
            | entry <- findDraftEntries (bookLedger state)
            , inRange scope (accountingDate entry)
            ]
        evidenceReviews =
            [ item "evidence" (idText (evidenceId evidence)) "unconfirmed-fields"
            | evidence <- findAllEvidence (bookEvidence state)
            , unconfirmed evidence
            ]
        unconfirmed evidence =
            isUnconfirmed (readField dfTransactionDate evidence)
                || isUnconfirmed (readField dfAmount evidence)
                || isUnconfirmed (readField dfCounterpartyName evidence)
        isUnconfirmed = \case
            UnconfirmedValue _ -> True
            _ -> False
        ruleReviews =
            [ item
                "legal-rule"
                (ruleIdText (ruleId rule) <> "@" <> T.show (ruleVersionNumber (ruleVersion rule)))
                "draft-rule"
            | set <- adoptedRuleSets (bookLegalRules state)
            , rule <- ruleSetRules set
            , review rule == LegalRule.Draft
            ]


-- hledger 形式の出力（FR-INT-001、T15-02） ----------------------------------
--
-- journal 形式（hledger.org の journal manual / SPEC-journal、2026-12-19 確認）：
-- 日付行（YYYY-MM-DD、任意で状態記号 !・摘要・; コメント）、明細行は字下げして
-- 科目名（単一空白まで、階層は : 区切り）、2 つ以上の空白、符号付き金額。
-- 取引内の金額合計はゼロでなければならない。借方を正、貸方を負とし、
-- 金額は最小単位（JPY は円）の整数に通貨コードを付ける。
-- 摘要・科目名の ;・改行・連続空白・: は形式を壊すので置き換える。
-- 貸借の合わない下書きは hledger が読めないため出さず、件数をコメントに明示する。

hledgerExport :: ExportScope -> BookState -> Either ExportError ExportDocument
hledgerExport scope state = do
    refusePartialScope scope
    entries <- traverse (hledgerEntry state) included
    pure
        ExportDocument {
            documentKind = "hledger"
            , documentFormat = ExportHledgerFormat
            , documentTable = Nothing
            , documentJson = Nothing
            , documentText = Just (T.unlines (header <> concat entries))
            , documentRows = length included
            , documentOmissions =
                [ OmissionHledgerDetails
                , OmissionDecisionRationale
                , OmissionRelations
                , OmissionEvidenceOriginals
                ]
            }
    where
        candidates =
            sortOn
                (\entry -> (accountingDate entry, entryId entry))
                [ entry
                | entry <- findPostedEntries (bookLedger state) <> findDraftEntries (bookLedger state)
                , inRange scope (accountingDate entry)
                ]
        (included, excluded) = partition balanced candidates
        balanced entry =
            sum
                [ signedAmount line
                | line <- journalLines entry
                ]
                == 0
                && not (null (journalLines entry))
        signedAmount line = case lineSide line of
            Debit -> minor (toMoney (lineAmount line))
            Credit -> negate (minor (toMoney (lineAmount line)))
        header =
            [ "; owl export hledger: a copy of the OWL ledger, not the original (FR-INT-003)"
            , "; plaintext, not encrypted. Amounts are signed minor units (JPY = yen); debit is positive."
            , "; drafts are marked ! and unbalanced drafts are excluded: "
                <> T.show (length excluded)
                <> " excluded"
            , "; omissions: decision rationale, relations, evidence originals (see owl export inspection)"
            , ""
            ]


hledgerEntry :: BookState -> JournalEntry -> Either ExportError [Text]
hledgerEntry state entry = do
    postings <- traverse (hledgerPosting state entry) (journalLines entry)
    pure $
        [ dayText (accountingDate entry)
            <> statusMark
            <> " "
            <> hledgerDescription (description entry)
            <> "  ; owl_entry:"
            <> idText (entryId entry)
            <> ", owl_kind:"
            <> entryKindCode (entryKind entry)
            <> ", owl_status:"
            <> entryStatusCode (entryStatus entry)
        ]
            <> postings
            <> [""]
    where
        statusMark = case entryStatus entry of
            Draft -> " !"
            Posted -> ""


hledgerPosting :: BookState -> JournalEntry -> JournalLine -> Either ExportError Text
hledgerPosting state _entry line = do
    account <-
        maybe
            (Left (UnknownExportAccount (lineAccount line)))
            Right
            (findAccount (lineAccount line) (bookChart state))
    subaccount <- case lineSubaccount line of
        Nothing -> Right Nothing
        Just subId ->
            maybe
                (Left (UnknownExportSubaccount subId))
                (Right . Just)
                (findSubaccount (lineAccount line) subId (bookChart state))
    counterparty <- case lineCounterparty line of
        Nothing -> Right Nothing
        Just counterpartyId' ->
            maybe
                (Left (UnknownExportCounterparty counterpartyId'))
                (Right . Just)
                (findCounterparty counterpartyId' (bookCounterparties state))
    let
        path =
            T.intercalate
                ":"
                ( map hledgerAccountComponent (accountPath state account)
                    <> maybe [] (\sub -> [hledgerAccountComponent (subaccountName sub)]) subaccount
                )
        amount = toMoney (lineAmount line)
        signed = case lineSide line of
            Debit -> minor amount
            Credit -> negate (minor amount)
        comment =
            T.concat
                [ maybe
                    ""
                    (\cp -> "  ; counterparty:" <> hledgerTagValue (counterpartyName (counterpartyContent cp)))
                    counterparty
                , maybe "" (\memo -> "  ; memo:" <> hledgerTagValue memo) (lineMemo line)
                ]
    pure
        ( "    "
            <> path
            <> "  "
            <> T.show signed
            <> " "
            <> currencyText amount
            <> comment
        )


-- | 科目の階層（根からその科目まで）。循環していても止まるよう辿った科目を覚える。
accountPath :: BookState -> Account -> [Text]
accountPath state = go []
    where
        go seen account
            | accountId account `elem` seen = [name account]
            | otherwise = case parent account >>= \p -> findAccount p (bookChart state) of
                Nothing -> [name account]
                Just parentAccount -> go (accountId account : seen) parentAccount <> [name account]


-- | 科目名の 1 要素：区切り文字（:・;・改行・連続空白・括弧の先頭）を潰す。
hledgerAccountComponent :: Text -> Text
hledgerAccountComponent raw =
    let
        cleaned =
            T.unwords . T.words $
                T.map
                    ( \case
                        ':' -> '：'
                        ';' -> '；'
                        '[' -> '［'
                        ']' -> '］'
                        '(' -> '（'
                        ')' -> '）'
                        c -> c
                    )
                    raw
    in
        if T.null cleaned then "unnamed" else cleaned


hledgerDescription :: Text -> Text
hledgerDescription raw =
    let
        cleaned = T.unwords . T.words $ T.map (\c -> if c == ';' then '；' else c) raw
    in
        if T.null cleaned then "(no description)" else cleaned


-- | タグの値：カンマと改行で終わってしまうため置き換える。
hledgerTagValue :: Text -> Text
hledgerTagValue = T.unwords . T.words . T.map (\c -> if c == ',' then '、' else c)


-- 専門家に見せる資料（FR-RUL-007、設計書 6.19.6、T15-03） -------------------
--
-- 任意の出力で、どの操作の条件にもしない。専門家が確認したかどうかは入力させない。
-- 書類の様式そのものは作らず、数字・根拠（構成要素・規則の版と出典・方針・判断）・
-- 要確認の項目を出す。書類名と付表名は国税庁の様式一覧で確認した（2026-12-19）が、
-- 欄単位の対応付けは未確定として各数字に明記し、推測で欄に当てはめない。

data AdvisorDocument
    = AdvisorBlueReturn
    | AdvisorIncomeExpense
    | AdvisorConsumptionTax
    | AdvisorCorporateStatements
    | AdvisorAccountBreakdown
    | AdvisorBusinessOverview
    deriving stock (Bounded, Enum, Eq, Show)


advisorDocumentCode :: AdvisorDocument -> Text
advisorDocumentCode = \case
    AdvisorBlueReturn -> "blue-return"
    AdvisorIncomeExpense -> "income-expense"
    AdvisorConsumptionTax -> "consumption-tax"
    AdvisorCorporateStatements -> "corporate-statements"
    AdvisorAccountBreakdown -> "account-breakdown"
    AdvisorBusinessOverview -> "business-overview"


parseAdvisorDocument :: Text -> Maybe AdvisorDocument
parseAdvisorDocument raw =
    lookup raw [(advisorDocumentCode document, document) | document <- [minBound .. maxBound]]


advisorDocumentTitle :: AdvisorDocument -> Text
advisorDocumentTitle = \case
    AdvisorBlueReturn -> "所得税の青色申告決算書に対応する資料"
    AdvisorIncomeExpense -> "収支内訳書に対応する資料"
    AdvisorConsumptionTax -> "消費税及び地方消費税の確定申告書と付表に対応する資料"
    AdvisorCorporateStatements -> "法人の決算書（貸借対照表・損益計算書・株主資本等変動計算書）に対応する資料"
    AdvisorAccountBreakdown -> "勘定科目内訳明細書に対応する資料"
    AdvisorBusinessOverview -> "法人事業概況説明書に対応する資料"


-- | 書類名の一次資料（国税庁の様式一覧、2026-12-19 確認）。欄の対応は含まない。
advisorSources :: AdvisorDocument -> [ExportValue]
advisorSources document =
    [ ValueObject
        [ ("authority", text "国税庁")
        , ("title", text title)
        , ("url", text url)
        , ("checked_on", text "2026-12-19")
        , ("scope", text "document-and-appendix-names-only; field-mapping-undecided")
        ]
    | (title, url) <- sources
    ]
    where
        sources = case document of
            AdvisorBlueReturn -> [incomeTaxForms]
            AdvisorIncomeExpense -> [incomeTaxForms]
            AdvisorConsumptionTax ->
                [
                    ( "消費税及び地方消費税の申告書・添付書類等"
                    , "https://www.nta.go.jp/taxes/tetsuzuki/shinsei/shinkoku/shohi/06.htm"
                    )
                ]
            AdvisorCorporateStatements -> [breakdownForms]
            AdvisorAccountBreakdown -> [breakdownForms]
            AdvisorBusinessOverview -> [breakdownForms]
        incomeTaxForms =
            ( "確定申告書等の様式・手引き等（令和８年分の所得税及び復興特別所得税の確定申告分）"
            , "https://www.nta.go.jp/taxes/shiraberu/shinkoku/syotoku/r08.htm"
            )
        breakdownForms =
            ( "勘定科目内訳明細書の標準フォーム等（令和６年３月１日以後終了事業年度分）"
            , "https://www.e-tax.nta.go.jp/hojin/gimuka/csv_jyoho2_meisai_20240325a.htm"
            )


advisorExport
    :: ExportFormat
    -> ExportScope
    -> Maybe AdvisorDocument
    -> BookState
    -> Either ExportError ExportDocument
advisorExport format scope specified state = do
    refusePartialScope scope
    case format of
        ExportHledgerFormat -> Left (UnsupportedExportFormat format)
        _ -> pure document
    where
        documentKind' = fromMaybe (defaultAdvisorDocument state) specified
        figures = advisorFigures scope documentKind' state
        reviews = needsReviewItems scope state
        omissions = [OmissionAdvisorMapping, OmissionEvidenceOriginals]
        sections =
            [ ("needs_review", ValueList reviews)
            , ("document", text (advisorDocumentCode documentKind'))
            , ("title", text (advisorDocumentTitle documentKind'))
            , ("notices", ValueList (map text advisorNotices))
            , ("taxpayer", taxpayerValue state)
            , ("offices", ValueList (map advisorOfficeValue offices))
            , ("figures", ValueList figures)
            , ("tax_assessments", ValueList (map taxAssessmentValue taxAssessments))
            ,
                ( "legal_rules"
                , ValueList
                    ( map
                        legalRuleValue
                        ( sortOn
                            (\rule -> (ruleIdText (ruleId rule), ruleVersionNumber (ruleVersion rule)))
                            (concatMap ruleSetRules (adoptedRuleSets (bookLegalRules state)))
                        )
                    )
                )
            , ("sources", ValueList (advisorSources documentKind'))
            ]
        document =
            ExportDocument {
                documentKind = "advisor"
                , documentFormat = format
                , documentTable = case format of
                    ExportCsv -> Just (tableOf advisorColumns figures)
                    _ -> Nothing
                , documentJson = case format of
                    ExportJson -> Just (envelope "advisor" scope omissions sections)
                    _ -> Nothing
                , documentText = case format of
                    ExportText -> Just (advisorText scope documentKind' reviews figures)
                    _ -> Nothing
                , documentRows = length figures
                , documentOmissions = omissions
                }
        offices = findAllOffices (bookOffices state)
        taxAssessments = sortOn taxAssessmentId (allTaxAssessments (bookTax state))


advisorNotices :: [Text]
advisorNotices =
    [ "not-a-filing-form"
    , "not-an-expert-guarantee"
    , "not-a-tax-authority-certification"
    , "field-mapping-undecided"
    , "optional-export-not-a-condition-of-any-operation"
    ]


advisorColumns :: [Text]
advisorColumns =
    [ "figure_key"
    , "label"
    , "account_code"
    , "account_type"
    , "debit_minor"
    , "credit_minor"
    , "net_minor"
    , "currency"
    , "mapping_status"
    ]


advisorOfficeValue :: Office.Office -> ExportValue
advisorOfficeValue office =
    ValueObject
        [ ("id", text (idText (officeId office)))
        , ("name", text (officeName (officeContent office)))
        ,
            ( "address"
            , ValueObject
                [ ("postal_code", maybeText (postalCode address))
                , ("lines", ValueList (map text (toList (addressLines address))))
                ]
            )
        , ("primary", ValueBool (isPrimary office))
        ]
    where
        address = officeAddress (officeContent office)


-- | 書類の指定がなければ、課税期間の属性（申告の種類・納税者の種類）から決める（6.19.6）。
defaultAdvisorDocument :: BookState -> AdvisorDocument
defaultAdvisorDocument state = case findTaxpayer (bookTaxpayer state) of
    Nothing -> AdvisorBlueReturn
    Just taxpayer -> case currentProfiles taxpayer of
        [] -> AdvisorBlueReturn
        profile : rest -> fromProfile (foldl later profile rest)
    where
        later a b = if profilePeriod a <= profilePeriod b then b else a
        fromProfile profile = case (profileTaxpayerType profile, profileFiling profile) of
            (Corporation, _) -> AdvisorCorporateStatements
            (IndividualBusiness, BlueReturn) -> AdvisorBlueReturn
            (IndividualBusiness, WhiteReturn) -> AdvisorIncomeExpense


{- | 数字の導出：確定仕訳だけを集計し、下書きは要確認に回す。
貸借対照表系の書類は範囲末日時点の残高、損益系は範囲内の増減、
消費税は記録された税務判定の集計（判定がない数字は作らない）。
各数字に構成要素（仕訳 ID・明細数）と導出方法を添える。
-}
advisorFigures :: ExportScope -> AdvisorDocument -> BookState -> [ExportValue]
advisorFigures scope document state = case document of
    AdvisorConsumptionTax -> consumptionFigures
    AdvisorBlueReturn -> balanceFigures <> flowFigures
    AdvisorIncomeExpense -> flowFigures
    AdvisorCorporateStatements -> balanceFigures <> flowFigures
    AdvisorAccountBreakdown -> breakdownFigures
    AdvisorBusinessOverview -> balanceFigures <> flowFigures
    where
        posted = findPostedEntries (bookLedger state)
        inScope entry = inRange scope (accountingDate entry)
        asOf entry = all (accountingDate entry <=) (scopeTo scope)
        accountFigures entries types =
            [ figureValue account totals entryIds
            | (account, totals, entryIds) <- totalsByAccount state entries
            , accountType account `elem` types
            ]
        balanceFigures = accountFigures (filter asOf posted) [Asset, Liability, Equity]
        flowFigures = accountFigures (filter inScope posted) [Income, Account.Expense]
        breakdownFigures = accountFigures (filter asOf posted) [Asset, Liability, Equity, Income, Account.Expense]
        consumptionFigures =
            [ ValueObject
                [ ("figure_key", text ("tax:" <> category <> ":" <> rate))
                , ("label", text ("消費税判定の集計 " <> category <> " " <> rate))
                , ("account_code", ValueNull)
                , ("account_type", text "consumption-tax-assessment")
                , ("debit_minor", text (T.show taxableTotal))
                , ("credit_minor", text (T.show taxTotal))
                , ("net_minor", text (T.show deductionTotal))
                , ("currency", text "JPY")
                , ("mapping_status", text "undecided")
                ,
                    ( "basis"
                    , ValueObject
                        [
                            ( "derivation"
                            , text "sum of recorded tax assessments (taxable / tax / deductible); no assessment, no figure"
                            )
                        , ("assessment_ids", ValueList (map (text . idText) ids))
                        , ("needs_review_count", integer (fromIntegral reviewCount))
                        ]
                    )
                ]
            | ((category, rate), group) <- groupedAssessments
            , let
                taxableTotal = sum [minor amount | a <- group, Just amount <- [taxableAmount (taxAssessmentInput a)]]
                taxTotal = sum [minor amount | a <- group, Just amount <- [taxAmount (taxAssessmentInput a)]]
                deductionTotal =
                    sum
                        [ minor amount
                        | a <- group
                        , amount <- case taxAssessmentDeduction a of
                            DeductionEligible eligible -> [eligible]
                            DeductionPartial _ eligible -> [eligible]
                            _ -> []
                        ]
                ids = map taxAssessmentId group
                reviewCount = length (filter needsReview group)
            ]
        groupedAssessments =
            Map.toList $
                Map.fromListWith
                    (<>)
                    [ (
                          ( taxCategoryCode (taxCategory input)
                          , maybe "rate-unknown" rationalText (taxRate input)
                          )
                      , [assessment]
                      )
                    | assessment <- allTaxAssessments (bookTax state)
                    , let
                        input = taxAssessmentInput assessment
                    ]


totalsByAccount
    :: BookState -> [JournalEntry] -> [(Account, (Integer, Integer, Int), [EntryId])]
totalsByAccount state entries =
    sortOn
        (\(account, _, _) -> code account)
        [ (account, totals, entryIds)
        | (accountId', (totals, entryIds)) <- Map.toList grouped
        , Just account <- [findAccount accountId' (bookChart state)]
        ]
    where
        grouped =
            Map.fromListWith
                merge
                [ ( lineAccount line
                  ,
                      (
                          ( if lineSide line == Debit then amount else 0
                          , if lineSide line == Credit then amount else 0
                          , 1
                          )
                      , [entryId entry]
                      )
                  )
                | entry <- entries
                , line <- journalLines entry
                , let
                    amount = minor (toMoney (lineAmount line))
                ]
        merge ((d1, c1, n1), ids1) ((d2, c2, n2), ids2) =
            ((d1 + d2, c1 + c2, n1 + n2), ids1 <> ids2)


figureValue :: Account -> (Integer, Integer, Int) -> [EntryId] -> ExportValue
figureValue account (debit, credit, lineCount) entryIds =
    ValueObject
        [ ("figure_key", text ("account:" <> code account))
        , ("label", text (name account))
        , ("account_code", text (code account))
        , ("account_type", text (T.toLower (T.pack (show (accountType account)))))
        , ("debit_minor", text (T.show debit))
        , ("credit_minor", text (T.show credit))
        , ("net_minor", text (T.show (debit - credit)))
        , ("currency", text "JPY")
        , ("mapping_status", text "undecided")
        ,
            ( "basis"
            , ValueObject
                [
                    ( "derivation"
                    , text "posted journal lines only; net = debit - credit (minor units)"
                    )
                , ("entry_ids", ValueList (map (text . idText) (Set.toList (Set.fromList entryIds))))
                , ("line_count", integer (fromIntegral lineCount))
                ]
            )
        ]


advisorText :: ExportScope -> AdvisorDocument -> [ExportValue] -> [ExportValue] -> Text
advisorText scope document reviews figures =
    T.unlines $
        [ "advisor: " <> advisorDocumentTitle document
        , "document: " <> advisorDocumentCode document
        , "scope: "
            <> maybe "-" dayText (scopeFrom scope)
            <> " .. "
            <> maybe "-" dayText (scopeTo scope)
        , "notices: " <> T.intercalate ", " advisorNotices
        , "needs_review: " <> T.show (length reviews)
        ]
            <> map reviewLine reviews
            <> ["figures (minor units, JPY; field mapping undecided):"]
            <> map figureLine figures
    where
        reviewLine = \case
            ValueObject pairs ->
                "  - "
                    <> T.intercalate
                        " "
                        [ fromMaybe "" (textOf "kind" pairs)
                        , fromMaybe "" (textOf "id" pairs)
                        , fromMaybe "" (textOf "reason" pairs)
                        ]
            _ -> "  -"
        figureLine = \case
            ValueObject pairs ->
                "  "
                    <> fromMaybe "" (textOf "account_code" pairs)
                    <> " "
                    <> fromMaybe "" (textOf "label" pairs)
                    <> " debit "
                    <> fromMaybe "" (textOf "debit_minor" pairs)
                    <> " credit "
                    <> fromMaybe "" (textOf "credit_minor" pairs)
                    <> " net "
                    <> fromMaybe "" (textOf "net_minor" pairs)
                    <> " JPY (mapping undecided)"
            _ -> ""
        textOf key pairs = case lookup key pairs of
            Just (ValueText value) -> Just value
            _ -> Nothing
