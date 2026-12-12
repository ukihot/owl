module Application.Port.Reporting.IssueReport
    ( IssueReportRequest (..)
    , IssueReportResponse (..)
    )
where

import Data.Text (Text)

import Domain.Reporting (Issuance)


data IssueReportRequest = IssueReportRequest {
    reportReference :: Text
    , reportIssuance :: Issuance
    }
    deriving stock (Eq, Show)


newtype IssueReportResponse = IssueReportResponse Text
    deriving stock (Eq, Show)
