-- | 報告と報告版の失敗（設計書 6.12・6.17.7〜6.17.8）。
module Owl.Domain.Reporting.Error
    ( ReportId
    , ReportLine (..)
    , ReportError (..)
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Owl.Domain.Book.Account (AccountId)
import Owl.Domain.Shared.Id

import Owl.Domain.Book.Account qualified as Account


type ReportId = Id 'KReport


-- | 修正した報告版の表示行：科目の行か、導出した行（キー）。
data ReportLine = AccountLine AccountId | DerivedLine Text
    deriving stock (Data, Eq, Generic, Ord, Show)


data ReportError
    = InvalidReportRange
    | ReportBasisMismatch
    | ReportContainsDrafts
    | UnsupportedReportVersion Integer
    | ReportNotFound ReportId
    | ReportAlreadyApproved ReportId
    | ReportNotApproved ReportId
    | ApprovalBeforePeriodEnd
    | IssueBeforeApproval
    | IssuedReportCannotBeReplaced ReportId
    | ReportAlreadyReplaced ReportId
    | EmptyReportTitle
    | EmptyIssueRecipient
    | DuplicateReportId ReportId
    | ReportUnknownAccounts [Account.AccountId]
    | AmendedReportNotIssued ReportId
    | LineageMismatch
    | RestatedLinesMissing [ReportLine]
    deriving stock (Data, Eq, Generic, Show)
