-- | 減価償却の計算と償却仕訳の生成（FR-AST-005）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Asset.RunDepreciation
    ( DepreciationEntry (..)
    , RunDepreciationRequest (..)
    , RunDepreciationResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


-- | 資源ごとに生成した償却の判断と仕訳。
data DepreciationEntry = DepreciationEntry
    { depreciatedResource :: Text
    , depreciationDecision :: Text
    , depreciationEntry :: Text
    }
    deriving stock (Eq, Show)


data RunDepreciationRequest = RunDepreciationRequest
    { rdpPeriod :: Text
    -- ^ 会計期間（例：@2027-03@）
    , rdpDate :: Day
    , rdpPost :: Bool
    -- ^ 利用者が確定を明示したときだけ確定する。既定では下書き
    }
    deriving stock (Eq, Show)


data RunDepreciationResponse = RunDepreciationResponse
    { responseDepreciations :: [DepreciationEntry]
    -- ^ 今回生成した償却。既に生成済みの月は含めない
    }
    deriving stock (Eq, Show)
