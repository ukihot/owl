-- | 帳簿へのコマンドと、その失敗。
module Owl.Domain.Book.Command
    ( BookCommand (..)
    , BookError (..)
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Owl.Domain.Book.Readiness (CheckInputs (..))
import Owl.Domain.Book.Settings hiding (applyEvent)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Reason (Reason)

import Owl.Domain.Assessment qualified as A
import Owl.Domain.Asset qualified as Asset
import Owl.Domain.Book.Account qualified as Account
import Owl.Domain.Clearing qualified as Clearing
import Owl.Domain.Closing qualified as Closing
import Owl.Domain.Correction qualified as Correction
import Owl.Domain.Counterparty qualified as Counterparty
import Owl.Domain.Decision qualified as Decision
import Owl.Domain.Evidence qualified as Evidence
import Owl.Domain.Fact qualified as Fact
import Owl.Domain.Ingestion qualified as Ingestion
import Owl.Domain.Ledger.Journal qualified as Journal
import Owl.Domain.LegalRule qualified as LegalRule
import Owl.Domain.Office qualified as Office
import Owl.Domain.Period.FiscalYear qualified as Period
import Owl.Domain.Policy qualified as Policy
import Owl.Domain.Preservation qualified as Preservation
import Owl.Domain.Reconciliation qualified as Reconciliation
import Owl.Domain.Redaction qualified as Redaction
import Owl.Domain.Reporting qualified as Report
import Owl.Domain.Storage qualified as Storage
import Owl.Domain.Tax qualified as Tax
import Owl.Domain.Taxpayer qualified as Taxpayer


data BookCommand
    = -- | 帳簿・初回事業所・会計年度・標準勘定科目の識別子。
      CreateBook BookId BookInput Office.OfficeId Office.OfficeInput Day Day [Account.AccountId]
    | ChangeBookSetting BookSetting Reason
    | WriteFact Fact.FactCommand
    | WriteJournal Journal.JournalCommand
    | WriteEvidence Evidence.EvidenceCommand
    | AdoptPolicy Policy.PolicyCommand
    | WriteAssessment A.AssessmentCommand
    | WriteLegalRules LegalRule.LegalRuleCommand
    | WriteDecision Decision.DecisionCommand
    | WriteIngestion Ingestion.IngestionCommand
    | WriteReconciliation Reconciliation.ReconciliationCommand
    | WriteAsset Asset.AssetCommand
    | WriteAccount Account.AccountCommand
    | WriteOffice Office.OfficeCommand
    | WriteCounterparty Counterparty.CounterpartyCommand
    | WriteTaxpayer Taxpayer.TaxpayerCommand
    | WritePreservation Preservation.PreservationCommand
    | WriteStorage Storage.StorageCommand
    | WriteTax Tax.TaxCommand
    | Redact Redaction.RedactionCommand
    | WritePeriod Period.PeriodCommand
    | WriteClearing Clearing.ClearingCommand
    | CorrectJournal Correction.CorrectionCommand
    | WriteClosing CheckInputs Closing.ClosingCommand
    | ApproveReport Report.ReportId Day
    | IssueReport Report.ReportId Report.Issuance
    | FinalizeReport Report.ReportId Report.ReportSpec Report.ReportEdition
    | AmendReport Report.ReportId Report.ReportEdition
    deriving stock (Data, Eq, Generic, Show)


data BookError
    = BookAlreadyCreated
    | BookNotCreated
    | InsufficientStandardAccountIds
    | DefaultPolicyReasonInvalid
    | BookSettingError BookSettingError
    | BookPeriodError Period.PeriodError
    | JournalDecisionUnavailable Decision.DecisionId
    | JournalResourceUnavailable Asset.ResourceId
    | BookJournalError Journal.JournalError
    | BookFactError Fact.FactError
    | BookEvidenceError Evidence.EvidenceError
    | BookPolicyError Policy.PolicyError
    | BookAssessmentError A.AssessmentError
    | BookLegalRuleError LegalRule.AdoptionError
    | BookDecisionError Decision.DecisionError
    | BookIngestionError Ingestion.IngestionError
    | BookReconciliationError Reconciliation.ReconciliationError
    | BookAssetError Asset.AssetError
    | BookAccountError Account.AccountError
    | BookOfficeError Office.OfficeError
    | BookCounterpartyError Counterparty.CounterpartyError
    | BookTaxpayerError Taxpayer.TaxpayerError
    | BookPreservationError Preservation.PreservationError
    | BookStorageError Storage.StorageError
    | BookTaxError Tax.TaxError
    | BookRedactionError Redaction.RedactionError
    | BookClearingError Clearing.ClearingError
    | BookCorrectionError Correction.CorrectionError
    | MissingReportBase
    | BookClosingError Closing.ClosingError
    | BookReportError Report.ReportError
    | AmendmentDecisionUnavailable Decision.DecisionId
    | RestatementNeedsErrorCorrection Decision.DecisionId
    | RestatementNeedsJudgedPriorPeriodError A.AssessmentId
    | RetrospectiveNeedsPolicyChange Decision.DecisionId
    | PolicyNotRetrospective PolicyRef
    deriving stock (Data, Eq, Generic, Show)
