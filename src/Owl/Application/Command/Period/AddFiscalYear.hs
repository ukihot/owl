-- | 会計年度の追加（FR-PRD-001）。
module Owl.Application.Command.Period.AddFiscalYear
    ( addFiscalYear
    )
where

import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Period.AddFiscalYear
import Owl.Domain.Book (BookCommand (..), BookState, bookYears)
import Owl.Domain.Period.FiscalYear
    ( FiscalYearId (..)
    , PeriodCommand (..)
    , fiscalYearId
    , fiscalYears
    , yearStart
    )


addFiscalYear
    :: CommandEnv -> BookState -> AddFiscalYearRequest -> Either AppError (Committed AddFiscalYearResponse)
addFiscalYear env state request = do
    committed <-
        commitCommands env state (WritePeriod (AddFiscalYear (afStart request) (afEnd request)) :| [])
    pure
        ( respond
            committed
            ( AddFiscalYearResponse
                . foldMap yearName
                . find ((== afStart request) . yearStart)
                . fiscalYears
                . bookYears
            )
        )
    where
        yearName y = let FiscalYearId t = fiscalYearId y in t
