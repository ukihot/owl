-- | 照合差異の説明（FR-REC-005）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Reconciliation.JustifyDifference
    ( JustifyDifferenceRequest (..)
    , JustifyDifferenceResponse (..)
    )
where

import Data.Text (Text)

import Owl.Domain.Reconciliation (DifferenceKind)


data JustifyDifferenceRequest = JustifyDifferenceRequest
    { jdReconciliation :: Text
    , jdItem :: Text
    -- ^ 観測情報（@OBS-@）または仕訳明細（@JE-xxxxxxxx/n@）
    , jdKind :: DifferenceKind
    , jdReason :: Text
    }
    deriving stock (Eq, Show)


newtype JustifyDifferenceResponse = JustifyDifferenceResponse {responseJustifiedReconciliation :: Text}
    deriving stock (Eq, Show)
