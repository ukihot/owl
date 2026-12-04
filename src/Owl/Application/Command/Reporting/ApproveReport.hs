module Owl.Application.Command.Reporting.ApproveReport (approveReport) where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Reporting.ApproveReport
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayReportIn, resolveReport)
import Owl.Domain.Book (BookCommand (..), BookState, bookReports)


approveReport
    :: CommandEnv -> BookState -> ApproveReportRequest -> Either AppError (Committed ApproveReportResponse)
approveReport env state request = do
    report <- requested (resolved (resolveReport (bookReports state) (reportReference request)))
    committed <- commitCommands env state (ApproveReport report (approvalDay request) :| [])
    pure (respond committed (ApproveReportResponse . flip displayReportIn report . bookReports))
