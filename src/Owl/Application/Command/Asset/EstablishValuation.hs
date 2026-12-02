{- | 固定資産の評価の開始（FR-AST-003）。資産計上の判断を根拠とし、
耐用年数・残存価額の見積りを会計判断として同じ Tx で記録する（FR-AST-004）。
-}
module Owl.Application.Command.Asset.EstablishValuation
    ( establishValuation
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Asset.EstablishValuation
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (toEstimateInput)
import Owl.Application.Port.Resolve.Reference
    ( displayDecisionIn
    , displayResourceIn
    , resolveDecision
    , resolveResource
    )
import Owl.Application.Port.Resolve.Value (resolveAccount, resolveAmount, resolveReason)
import Owl.Domain.Asset (AssetAccounts (..), AssetCommand (..))
import Owl.Domain.Book (BookCommand (..), BookState, bookAssets, bookChart, bookDecisions)
import Owl.Domain.Shared.Money (toMoney)


establishValuation
    :: CommandEnv
    -> BookState
    -> EstablishValuationRequest
    -> Either AppError (Committed EstablishValuationResponse)
establishValuation env state request = do
    (resource, recognition, accounts, cost, reason) <-
        requested
            ( (,,,,)
                <$> resolved (resolveResource (bookAssets state) (evResource request))
                <*> resolved (resolveDecision (bookDecisions state) (evRecognition request))
                <*> ( AssetAccounts
                        <$> account (evAssetAccount request)
                        <*> account (evAccumulatedAccount request)
                        <*> account (evExpenseAccount request)
                    )
                <*> resolved (resolveAmount (evCost request))
                <*> resolved (resolveReason "reason" (evReason request))
            )
    committed <-
        commitCommands env state $
            WriteAsset
                ( EstablishValuation
                    resource
                    recognition
                    estimate
                    accounts
                    (toMoney cost)
                    (toEstimateInput (evEstimate request))
                    reason
                )
                :| []
    pure $
        respond committed $ \after ->
            EstablishValuationResponse
                (displayResourceIn (bookAssets after) resource)
                (displayDecisionIn (bookDecisions after) estimate)
    where
        estimate = freshId 1 env
        account = resolved . resolveAccount (bookChart state)
