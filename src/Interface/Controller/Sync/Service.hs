{- | コントローラー：同期のプロセスの起動・停止・確認（@owl sync@）と、その本体（@owl serve@）の表示。
競合の確認・解決と Quarantine の確認・破棄もここで受け取る。判断は基盤層とドメインにあり、
hushway は知らない。本体の動かし方は起動の組み立て（@app/Main.hs@）から受け取る。
-}
module Interface.Controller.Sync.Service
    ( runSyncStart
    , runSyncStop
    , runSyncStatus
    , runSyncConflicts
    , runSyncResolve
    , runSyncQuarantine
    , resolveQuarantineObject
    , runServe
    )
where

import Data.Char (isHexDigit)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (toList)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import System.Environment (getExecutablePath)
import System.IO (hFlush, stdout)

import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.UUID.Types qualified as UUID

import Domain.Shared.Actor (declaredUser)
import Domain.Shared.IdResolution (ResolutionResult (..), displayIdAmong, resolveId)
import Infrastructure.OpenBook
    ( ConflictReport (..)
    , Failure (NotSaved)
    , KeyStore
    , QuarantineReason (EquivocationReason)
    , Quarantined (..)
    , StoreError
    , SyncFailure
    , discardQuarantine
    , listQuarantine
    , resolveConflict
    , startSync
    , stopSync
    , syncBook
    , syncConflicts
    , syncCounts
    , syncReport
    )
import Interface.Catalog.Language (Language)
import Interface.Catalog.Token (defaultActorName, hyphen)
import Interface.Cli (Service (..), serviceOptions)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Failure (plainLabels, presentFailure)
import Interface.Presenter.Sync.Service
import Query.SyncView (SyncView)


runSyncStart :: Language -> Service -> IO Outcome
runSyncStart lang service = do
    exe <- getExecutablePath
    presentSyncStart lang <$> startSync exe (serviceOptions service) (serviceBook service)


runSyncStop :: Language -> FilePath -> IO Outcome
runSyncStop lang book = presentSyncStop lang <$> stopSync book


runSyncStatus :: Language -> KeyStore -> UUID -> FilePath -> IO Outcome
runSyncStatus lang keys peer book =
    syncBook book >>= \case
        Left e -> pure (presentServeEnd lang (Left e))
        Right () -> do
            report <- syncReport book
            counts <- syncCounts keys book peer
            pure (presentSyncReport lang report (Just counts))


runSyncConflicts :: Language -> KeyStore -> UUID -> FilePath -> IO Outcome
runSyncConflicts lang keys peer book =
    inBook lang book $
        syncConflicts keys book peer >>= \case
            Left err -> pure (storeFailure lang err)
            Right found -> pure (presentConflicts lang found)


runSyncResolve :: Language -> KeyStore -> UUID -> FilePath -> Text -> Text -> IO Outcome
runSyncResolve lang keys peer book keep reason =
    inBook lang book $
        syncConflicts keys book peer >>= \case
            Left err -> pure (storeFailure lang err)
            Right Nothing -> pure (presentResolveNoConflict lang)
            Right (Just (report, _))
                | null (conflictKinds report) -> pure (presentResolveMergeable lang)
                | otherwise -> case resolveId keep tips of
                    Resolved tip ->
                        resolveConflict keys book peer (declaredUser defaultActorName) tip reason >>= \case
                            Left err -> pure (storeFailure lang err)
                            Right (Left mergeError) -> pure (presentMergeError lang mergeError)
                            Right (Right ()) ->
                                pure (presentResolved lang (displayIdAmong tips tip))
                    Ambiguous _ -> pure (presentResolveAmbiguous lang keep)
                    _ -> pure (presentResolveBadTip lang keep)
                where
                    tips = toList (conflictTips report)


runSyncQuarantine :: Language -> FilePath -> Maybe Text -> Bool -> IO Outcome
runSyncQuarantine lang book discard force =
    inBook lang book $ case discard of
        Nothing -> presentQuarantine lang <$> listQuarantine book
        Just wanted -> do
            items <- listQuarantine book
            case resolveQuarantineObject wanted items of
                Left True -> pure (presentQuarantineAmbiguous lang wanted)
                Left False -> pure (presentQuarantineNotFound lang wanted)
                Right item
                    | quarantinedReason item == Just EquivocationReason && not force ->
                        pure (presentQuarantineProtected lang (quarantinedObject item))
                    | otherwise -> do
                        discarded <- discardQuarantine book (quarantinedObject item) force
                        pure
                            ( if discarded
                                then presentQuarantineDiscarded lang (quarantinedObject item)
                                else presentQuarantineDiscardFailed lang (quarantinedObject item)
                            )


{- | Quarantine の ID の解決：正式な UUID、または末尾 6 桁以上の一意な省略形。
'Left' の 'True' は曖昧、'False' は見つからない・短すぎる・読めない。
-}
resolveQuarantineObject :: Text -> [Quarantined] -> Either Bool Quarantined
resolveQuarantineObject wanted items = case UUID.fromText (T.toLower wanted) of
    Just objectId -> found [item | item <- items, quarantinedObject item == objectId]
    Nothing
        | T.length suffix < 6 || not (T.all isHexDigit suffix) -> Left False
        | otherwise ->
            found
                [ item
                | item <- items
                , suffix
                    `T.isSuffixOf` T.replace hyphen mempty (UUID.toText (quarantinedObject item))
                ]
    where
        suffix = T.toLower wanted
        found = \case
            [item] -> Right item
            [] -> Left False
            _ -> Left True


-- | 状態が変わるたびに標準出力に示しながら、終わるまで動かす。
runServe :: Language -> ((SyncView -> IO ()) -> IO (Either SyncFailure ())) -> IO Outcome
runServe lang serve =
    presentServeEnd lang <$> serve \v -> do
        traverse_ (TIO.hPutStrLn stdout) (presentSyncView lang v)
        -- 出力をファイルやパイプにつないでも、溜めずに示す
        hFlush stdout


inBook :: Language -> FilePath -> IO Outcome -> IO Outcome
inBook lang book action =
    syncBook book >>= \case
        Left e -> pure (presentSyncFailure lang e)
        Right () -> action


storeFailure :: Language -> StoreError -> Outcome
storeFailure lang err = Outcome (presentFailure lang plainLabels (NotSaved err)) 4
