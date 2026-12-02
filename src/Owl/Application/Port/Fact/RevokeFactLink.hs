-- | 経済的事実の間の関係の取消（FR-TRC-007）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Fact.RevokeFactLink
    ( RevokeFactLinkRequest (..)
    , RevokeFactLinkResponse (..)
    )
where

import Data.Text (Text)


data RevokeFactLinkRequest = RevokeFactLinkRequest
    { rflLink :: Text
    , rflReason :: Text
    }
    deriving stock (Eq, Show)


newtype RevokeFactLinkResponse = RevokeFactLinkResponse {responseRevokedFactLink :: Text}
    deriving stock (Eq, Show)
