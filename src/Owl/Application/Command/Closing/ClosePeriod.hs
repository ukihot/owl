{- | 月次の締め（FR-CLS-001）。検証はドメインが行い、警告・未実施の検証は理由付きの承認がなければ拒否する（FR-CLS-003）。
締めと同じ Tx で、試算表・貸借対照表・損益計算書を確定する（FR-CLS-005）。
-}
module Owl.Application.Command.Closing.ClosePeriod
    ( closePeriod
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Data.Text qualified as T

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Closing.ClosePeriod
import Owl.Application.Port.Resolve.Input (resolveAck)
import Owl.Application.Port.Resolve.Reference (displayCloseIn, displayReportIn)
import Owl.Domain.Book (BookCommand (..), BookState, bookClosings, bookReports)
import Owl.Domain.Closing (CloseReportIds (..), ClosingCommand (..), closeReports, findClose)
import Owl.Domain.Period.FiscalYear (PeriodId (..))


closePeriod
    :: CommandEnv -> BookState -> ClosePeriodRequest -> Either AppError (Committed ClosePeriodResponse)
closePeriod env state request = do
    acks <- requested (traverse resolveAck (cpAcknowledgements request))
    committed <-
        commitCommands
            env
            state
            ( WriteClosing
                (cpInputs request)
                (ClosePeriod close (PeriodId (T.strip (cpPeriod request))) reports acks)
                :| []
            )
    pure $
        respond committed $ \after ->
            ClosePeriodResponse
                (displayCloseIn (bookClosings after) close)
                ( map
                    (displayReportIn (bookReports after))
                    (foldMap closeReports (findClose close (bookClosings after)))
                )
    where
        close = freshId 1 env
        reports = CloseReportIds (freshId 2 env) (freshId 3 env) (freshId 4 env)
