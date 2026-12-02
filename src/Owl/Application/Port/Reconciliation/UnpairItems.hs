-- | 明細と仕訳明細の対応付けの解除（FR-REC-004）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Reconciliation.UnpairItems
    ( UnpairItemsRequest (..)
    , UnpairItemsResponse (..)
    )
where

import Data.Text (Text)


data UnpairItemsRequest = UnpairItemsRequest
    { unpReconciliation :: Text
    , unpObservation :: Text
    , unpReason :: Text
    }
    deriving stock (Eq, Show)


newtype UnpairItemsResponse = UnpairItemsResponse {responseUnpairedReconciliation :: Text}
    deriving stock (Eq, Show)
