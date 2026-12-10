module Application.Command.Reporting.IssueReport (issueReport) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Reporting.IssueReport
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayReportIn, resolveReport)
import Domain.Book (BookCommand (..), BookState, bookReports)


issueReport
    :: CommandEnv -> BookState -> IssueReportRequest -> Either AppError (Committed IssueReportResponse)
issueReport env state request = do
    report <- requested (resolved (resolveReport (bookReports state) (reportReference request)))
    committed <- commitCommands env state (IssueReport report (reportIssuance request) :| [])
    pure (respond committed (IssueReportResponse . flip displayReportIn report . bookReports))
