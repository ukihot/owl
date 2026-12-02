-- | 経済的資源の使用開始（FR-AST-002）。償却はこの月から始まる。
module Owl.Application.Command.Asset.MarkAvailable
    ( markAvailable
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Owl.Application.Command.Env
import Owl.Application.Command.Error
import Owl.Application.Command.Run
import Owl.Application.Port.Asset.MarkAvailable
import Owl.Application.Port.Resolve.Error (resolved)
import Owl.Application.Port.Resolve.Reference (displayResourceIn, resolveResource)
import Owl.Application.Port.Resolve.Value (resolveReason)
import Owl.Domain.Asset (AssetCommand (..))
import Owl.Domain.Book (BookCommand (..), BookState, bookAssets)


markAvailable
    :: CommandEnv -> BookState -> MarkAvailableRequest -> Either AppError (Committed MarkAvailableResponse)
markAvailable env state request = do
    (resource, reason) <-
        requested
            ( (,)
                <$> resolved (resolveResource (bookAssets state) (avResource request))
                <*> resolved (resolveReason "reason" (avReason request))
            )
    committed <-
        commitCommands env state (WriteAsset (MarkAvailable resource (avDate request) reason) :| [])
    pure (respond committed (MarkAvailableResponse . flip displayResourceIn resource . bookAssets))
