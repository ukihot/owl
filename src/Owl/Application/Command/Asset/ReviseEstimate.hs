{- | 耐用年数・残存価額の見積りの変更（FR-AST-006）。変更は適用開始日からの新しい版として、
理由とともに会計判断に残る。以前の版と、それに基づく償却は変わらない。
-}
module Owl.Application.Command.Asset.ReviseEstimate
    ( reviseEstimate
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Asset.ReviseEstimate
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Input (toEstimateInput)
import Owl.Application.Port.Resolve.Reference
    ( displayDecisionIn
    , displayResourceIn
    , resolveResource
    )
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Asset (AssetCommand (..))
import Owl.Domain.Book (BookCommand (..), BookState, bookAssets, bookDecisions)


reviseEstimate
    :: CommandEnv
    -> BookState
    -> ReviseEstimateRequest
    -> Either AppError (Committed ReviseEstimateResponse)
reviseEstimate env state request = do
    (resource, reason) <-
        requested
            ( (,)
                <$> resolved (resolveResource (bookAssets state) (rvResource request))
                <*> resolved (resolveReason "reason" (rvReason request))
            )
    committed <-
        commitCommands env state $
            WriteAsset
                ( ReviseEstimate
                    resource
                    estimate
                    (rvEffectiveFrom request)
                    (toEstimateInput (rvEstimate request))
                    reason
                )
                :| []
    pure $
        respond committed $ \after ->
            ReviseEstimateResponse
                (displayResourceIn (bookAssets after) resource)
                (displayDecisionIn (bookDecisions after) estimate)
    where
        estimate = freshId 1 env
