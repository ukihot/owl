-- | 年次の締め（FR-CLS-017）。すべての月が締められた年度だけを締め、翌年度を同じ Tx で追加する。
module Owl.Application.Command.Closing.CloseYear
    ( closeYear
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Data.Text qualified as T

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Closing.CloseYear
import Owl.Application.Port.Resolve.Input (resolveAck)
import Owl.Application.Port.Resolve.Reference (displayCloseIn, displayReportIn)
import Owl.Domain.Book (BookCommand (..), BookState, bookClosings, bookReports)
import Owl.Domain.Closing (CloseReportIds (..), ClosingCommand (..), closeReports, findClose)
import Owl.Domain.Period.FiscalYear (FiscalYearId (..))


closeYear
    :: CommandEnv -> BookState -> CloseYearRequest -> Either AppError (Committed CloseYearResponse)
closeYear env state request = do
    acks <- requested (traverse resolveAck (cyAcknowledgements request))
    committed <-
        commitCommands
            env
            state
            ( WriteClosing
                (cyInputs request)
                (CloseYear close (FiscalYearId (T.strip (cyYear request))) reports acks)
                :| []
            )
    pure $
        respond committed $ \after ->
            CloseYearResponse
                (displayCloseIn (bookClosings after) close)
                ( map
                    (displayReportIn (bookReports after))
                    (foldMap closeReports (findClose close (bookClosings after)))
                )
    where
        close = freshId 1 env
        reports = CloseReportIds (freshId 2 env) (freshId 3 env) (freshId 4 env)
