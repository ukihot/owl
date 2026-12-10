-- | 会計年度の追加（FR-PRD-001）。
module Application.Command.Period.AddFiscalYear
    ( addFiscalYear
    )
where

import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Period.AddFiscalYear
import Domain.Book (BookCommand (..), BookState, bookYears)
import Domain.Period.FiscalYear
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
