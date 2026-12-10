{- | 固定資産の売却・除却（FR-AST-007）。処分の事実を根拠に、処分損益の判断と仕訳を同じ Tx で記録する。
利用者が確定を明示したときだけ仕訳を確定する。
-}
module Application.Command.Asset.DisposeAsset
    ( disposeAsset
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Asset.DisposeAsset
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference
    ( displayDecisionIn
    , displayEntryIn
    , displayResourceIn
    , resolveFact
    , resolveResource
    )
import Application.Port.Resolve.Value (resolveAccount, resolveReason)
import Domain.Asset (AssetCommand (..), DisposalAccounts (..))
import Domain.Book
    ( BookCommand (..)
    , BookState
    , bookAssets
    , bookChart
    , bookDecisions
    , bookFacts
    , bookLedger
    )
import Domain.Shared.Money (Currency (..), Money (..))


disposeAsset
    :: CommandEnv -> BookState -> DisposeAssetRequest -> Either AppError (Committed DisposeAssetResponse)
disposeAsset env state request = do
    (resource, fact, accounts, reason) <-
        requested
            ( (,,,)
                <$> resolved (resolveResource (bookAssets state) (dsResource request))
                <*> resolved (resolveFact (bookFacts state) (dsFact request))
                <*> ( DisposalAccounts
                        <$> account (dsCashAccount request)
                        <*> account (dsGainAccount request)
                        <*> account (dsLossAccount request)
                    )
                <*> resolved (resolveReason "reason" (dsReason request))
            )
    committed <-
        commitCommands env state $
            WriteAsset
                ( DisposeAsset
                    resource
                    fact
                    decision
                    entry
                    (dsDate request)
                    (Money JPY (dsProceeds request))
                    accounts
                    reason
                    (dsPost request)
                )
                :| []
    pure $
        respond committed $ \after ->
            DisposeAssetResponse
                (displayResourceIn (bookAssets after) resource)
                (displayDecisionIn (bookDecisions after) decision)
                (displayEntryIn (bookLedger after) entry)
    where
        decision = freshId 1 env
        entry = freshId 2 env
        account = resolved . resolveAccount (bookChart state)
