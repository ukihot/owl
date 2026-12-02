-- | 締めの再開（FR-CLS-018）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Closing.ReopenClose
    ( ReopenCloseRequest (..)
    , ReopenCloseResponse (..)
    )
where

import Data.Text (Text)


data ReopenCloseRequest = ReopenCloseRequest
    { roClose :: Text
    , roReason :: Text
    }
    deriving stock (Eq, Show)


newtype ReopenCloseResponse = ReopenCloseResponse {responseReopenedClose :: Text}
    deriving stock (Eq, Show)
