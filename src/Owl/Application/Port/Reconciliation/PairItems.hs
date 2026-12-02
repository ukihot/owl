-- | 明細と仕訳明細の対応付け（FR-REC-003, FR-REC-004）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Reconciliation.PairItems
    ( PairItemsRequest (..)
    , PairItemsResponse (..)
    )
where

import Data.Text (Text)


data PairItemsRequest = PairItemsRequest
    { pairReconciliation :: Text
    , pairObservation :: Text
    , pairLine :: Text
    -- ^ @JE-xxxxxxxx/n@
    , pairManualReason :: Maybe Text
    -- ^ 省略すると、事実と判断を辿った一意の候補だけを対応付ける
    }
    deriving stock (Eq, Show)


newtype PairItemsResponse = PairItemsResponse {responsePairedReconciliation :: Text}
    deriving stock (Eq, Show)
