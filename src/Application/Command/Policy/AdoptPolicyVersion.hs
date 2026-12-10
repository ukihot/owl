{- | 会計方針の新しい版の採用（FR-POL-003）。
指定しない項目は、適用開始日に適用されている版（なければ既定の内容）を引き継ぐ。
-}
module Application.Command.Policy.AdoptPolicyVersion
    ( adoptPolicyVersion
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Policy.AdoptPolicyVersion
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Value (resolveAmount, resolveReason)
import Domain.Book (BookCommand (..), BookState, bookPolicies)
import Domain.Policy
    ( PolicyCommand (..)
    , PolicyContent (..)
    , applicablePolicy
    , defaultPolicyContent
    , versionContent
    , versionRef
    )
import Domain.Shared.Id (defaultPolicyId, displayPolicyRef)
import Domain.Shared.Money (toMoney)


adoptPolicyVersion
    :: CommandEnv
    -> BookState
    -> AdoptPolicyVersionRequest
    -> Either AppError (Committed AdoptPolicyVersionResponse)
adoptPolicyVersion env state request = do
    (threshold, reason) <-
        requested
            ( (,)
                <$> traverse (resolved . resolveAmount) (apCapitalizationThreshold request)
                <*> resolved (resolveReason "reason" (apReason request))
            )
    let
        content =
            base
                { policyTransition = apTransition request
                , policyRounding = fromMaybe (policyRounding base) (apRounding request)
                , capitalizationThreshold = maybe (capitalizationThreshold base) toMoney threshold
                }
    committed <-
        commitCommands
            env
            state
            (AdoptPolicy (AdoptPolicyVersion defaultPolicyId content effective reason) :| [])
    pure
        ( respond
            committed
            ( AdoptPolicyVersionResponse
                . foldMap (displayPolicyRef . versionRef)
                . applicablePolicy effective
                . bookPolicies
            )
        )
    where
        effective = apEffectiveFrom request
        base = maybe defaultPolicyContent versionContent (applicablePolicy effective (bookPolicies state))
