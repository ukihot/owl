-- | 報告の確定（FR-RPT-016）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Reporting.FinalizeReport
    ( ReportRangeRequest (..)
    , FinalizeReportRequest (..)
    , FinalizeReportResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Domain.Reporting (ReportBasis, ReportKind, ReportStatus)


-- | 報告の対象：ある日の時点（残高）または期間（損益）。
data ReportRangeRequest = AsOf Day | Between Day Day
    deriving stock (Eq, Show)


data FinalizeReportRequest = FinalizeReportRequest
    { frKind :: ReportKind
    , frRange :: ReportRangeRequest
    , frBasis :: ReportBasis
    , frTitle :: Maybe Text
    , frNotes :: [Text]
    , frReplaces :: Maybe (Text, Text)
    -- ^ 差し替える版の参照と理由。
    }
    deriving stock (Eq, Show)


data FinalizeReportResponse = FinalizeReportResponse
    { responseReport :: Text
    , responseReportStatus :: ReportStatus
    }
    deriving stock (Eq, Show)
