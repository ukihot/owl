-- | 月次の締め（FR-CLS-001〜005）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Closing.ClosePeriod
    ( ClosePeriodRequest (..)
    , ClosePeriodResponse (..)
    )
where

import Data.Text (Text)

import Owl.Application.Port.Resolve.Input (AckRequest)
import Owl.Domain.Book (CheckInputs)


data ClosePeriodRequest = ClosePeriodRequest
    { cpPeriod :: Text
    -- ^ 会計期間（例：@2027-01@）
    , cpAcknowledgements :: [AckRequest]
    -- ^ 承認する警告・未実施の検証と、その理由
    , cpInputs :: CheckInputs
    -- ^ Infrastructure が調べた証憑ファイルの状態と外部の検証の結果
    }
    deriving stock (Eq, Show)


data ClosePeriodResponse = ClosePeriodResponse
    { responseClose :: Text
    , responseCloseReports :: [Text]
    -- ^ 締めで確定した試算表・貸借対照表・損益計算書
    }
    deriving stock (Eq, Show)
