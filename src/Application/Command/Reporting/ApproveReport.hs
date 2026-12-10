module Application.Command.Reporting.ApproveReport (approveReport) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Reporting.ApproveReport
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayReportIn, resolveReport)
import Domain.Book (BookCommand (..), BookState, bookReports)


approveReport
    :: CommandEnv -> BookState -> ApproveReportRequest -> Either AppError (Committed ApproveReportResponse)
approveReport env state request = do
    report <- requested (resolved (resolveReport (bookReports state) (reportReference request)))
    committed <- commitCommands env state (ApproveReport report (approvalDay request) :| [])
    pure (respond committed (ApproveReportResponse . flip displayReportIn report . bookReports))
