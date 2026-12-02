-- | 会計年度の追加（FR-PRD-001, FR-PRD-002）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Period.AddFiscalYear
    ( AddFiscalYearRequest (..)
    , AddFiscalYearResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data AddFiscalYearRequest = AddFiscalYearRequest
    { afStart :: Day
    , afEnd :: Day
    }
    deriving stock (Eq, Show)


newtype AddFiscalYearResponse = AddFiscalYearResponse {responseFiscalYear :: Text}
    deriving stock (Eq, Show)
