-- | 会計方針の新しい版の採用（FR-POL-003〜005）：リクエストとレスポンス（Port）。
module Owl.Application.Port.Policy.AdoptPolicyVersion
    ( AdoptPolicyVersionRequest (..)
    , PolicyTransition (..)
    , AdoptPolicyVersionResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Domain.Policy (PolicyTransition (..))
import Owl.Domain.Shared.Money (RoundingMethod)


{- | 既定の会計方針に新しい版を採用する。指定しない項目は、適用開始日に適用されている版を引き継ぐ。
版は変更できず、変更は常に理由付きの新しい版として記録される（PO4）。
-}
data AdoptPolicyVersionRequest = AdoptPolicyVersionRequest
    { apTransition :: PolicyTransition
    , apEffectiveFrom :: Day
    , apRounding :: Maybe RoundingMethod
    , apCapitalizationThreshold :: Maybe Integer
    , apReason :: Text
    }
    deriving stock (Eq, Show)


-- | 採用した版の参照（例：@owl-jp-ifrs-oriented\@2@）。
newtype AdoptPolicyVersionResponse = AdoptPolicyVersionResponse {responsePolicyVersion :: Text}
    deriving stock (Eq, Show)
