-- | 経済的資源の使用開始（FR-AST-002）。償却はこの月から始まる。
module Application.Command.Asset.MarkAvailable
    ( markAvailable
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Asset.MarkAvailable
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayResourceIn, resolveResource)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Asset (AssetCommand (..))
import Domain.Book (BookCommand (..), BookState, bookAssets)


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
