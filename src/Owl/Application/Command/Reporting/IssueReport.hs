module Owl.Application.Command.Reporting.IssueReport (issueReport) where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Reporting.IssueReport
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayReportIn, resolveReport)
import Owl.Domain.Book (BookCommand (..), BookState, bookReports)


issueReport
    :: CommandEnv -> BookState -> IssueReportRequest -> Either AppError (Committed IssueReportResponse)
issueReport env state request = do
    report <- requested (resolved (resolveReport (bookReports state) (reportReference request)))
    committed <- commitCommands env state (IssueReport report (reportIssuance request) :| [])
    pure (respond committed (IssueReportResponse . flip displayReportIn report . bookReports))
