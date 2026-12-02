-- | 年次の締め（FR-CLS-017）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Closing.CloseYear
    ( CloseYearRequest (..)
    , CloseYearResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (AckRequest)
import Owl.Domain.Book (CheckInputs)


data CloseYearRequest = CloseYearRequest
    { cyYear :: Text
    -- ^ 会計年度（例：@FY2027@）
    , cyAcknowledgements :: [AckRequest]
    , cyInputs :: CheckInputs
    }
    deriving stock (Eq, Show)


data CloseYearResponse = CloseYearResponse
    { responseYearClose :: Text
    , responseYearCloseReports :: [Text]
    }
    deriving stock (Eq, Show)
