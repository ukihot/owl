module Owl.Application.Port.Reporting.ApproveReport
    ( ApproveReportRequest (..)
    , ApproveReportResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data ApproveReportRequest = ApproveReportRequest
    { reportReference :: Text
    , approvalDay :: Day
    }
    deriving stock (Eq, Show)


newtype ApproveReportResponse = ApproveReportResponse Text
    deriving stock (Eq, Show)
