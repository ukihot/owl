-- | 経済的資源の登録（FR-AST-001）。取得の経済的事実を由来として残す。
module Application.Command.Asset.RegisterResource
    ( registerResource
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Asset.RegisterResource
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayResourceIn, resolveFact)
import Domain.Asset (AssetCommand (..), ResourceInput (..))
import Domain.Book (BookCommand (..), BookState, bookAssets, bookFacts)


registerResource
    :: CommandEnv
    -> BookState
    -> RegisterResourceRequest
    -> Either AppError (Committed RegisterResourceResponse)
registerResource env state request = do
    facts <- requested (traverse (resolved . resolveFact (bookFacts state)) (rgFacts request))
    let
        input =
            ResourceInput {
                resourceName = rgName request
                , acquiredOn = rgAcquiredOn request
                , availableOn = rgAvailableOn request
                , serialNumber = rgSerialNumber request
                , acquisitionFacts = facts
                }
    committed <- commitCommands env state (WriteAsset (RegisterResource resource input) :| [])
    pure (respond committed (RegisterResourceResponse . flip displayResourceIn resource . bookAssets))
    where
        resource = freshId 1 env
