{- | 耐用年数・残存価額の見積りの変更（FR-AST-006）。変更は適用開始日からの新しい版として、
理由とともに会計判断に残る。以前の版と、それに基づく償却は変わらない。
-}
module Application.Command.Asset.ReviseEstimate
    ( reviseEstimate
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Asset.ReviseEstimate
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (toEstimateInput)
import Application.Port.Resolve.Reference
    ( displayDecisionIn
    , displayResourceIn
    , resolveResource
    )
import Application.Port.Resolve.Value (resolveReason)
import Domain.Asset (AssetCommand (..))
import Domain.Book (BookCommand (..), BookState, bookAssets, bookDecisions)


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
