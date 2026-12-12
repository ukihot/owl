-- | 新規帳簿の鍵の初期化と復旧パッケージの保管。
module Infrastructure.Store.Initialize
    ( initializeBook
    , initializeBookAs
    , initializeBookWith
    , recoverBookKeys
    , rotateBookKeys
    , recoveryFile
    )
where

import Data.Bifunctor (first)
import Data.UUID.Types (UUID)
import Data.Word (Word32)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))

import Data.ByteString.Lazy qualified as LBS

import Domain.Book.Transaction (isDiverged)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Crypto.Recovery
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Store.Identity
import Infrastructure.Store.Layout
import Infrastructure.Store.Manifest (saveManifest)
import Infrastructure.Store.Tx (LoadReport (..), StoredBook (..), loadBook)


recoveryFile :: FilePath -> FilePath
recoveryFile root = storeDir root </> "recovery" </> "initial.owl"


initializeBook
    :: KeyStore -> FilePath -> UUID -> (RecoveryCode -> IO Bool) -> IO (Either StoreError ())
initializeBook keys root peer confirm = do
    repo <- ($ 0) <$> newIdSupply
    initializeBookAs keys root repo peer confirm


initializeBookAs
    :: KeyStore -> FilePath -> UUID -> UUID -> (RecoveryCode -> IO Bool) -> IO (Either StoreError ())
initializeBookAs keys root repo peer confirm = guarded $ withLock root peer $ unlessBook root do
    code <- newRecoveryCode
    confirmed <- confirm code
    if not confirmed
        then pure (Left (StoreFailed RecoveryCodeNotConfirmed))
        else writeKeys keys root repo code peer


-- | 利用者が書き留めたと確かめた復旧コードで、新しい帳簿の鍵を作る（画面で確かめた後。9.8.5）。
initializeBookWith :: KeyStore -> FilePath -> UUID -> RecoveryCode -> IO (Either StoreError ())
initializeBookWith keys root peer code = do
    repo <- ($ 0) <$> newIdSupply
    guarded $ withLock root peer $ unlessBook root (writeKeys keys root repo code peer)


-- | 既に帳簿（@owl.toml@ か @store/@）があるフォルダには作らない。ほかのファイルはあってよい。
unlessBook :: FilePath -> IO (Either StoreError ()) -> IO (Either StoreError ())
unlessBook root action = do
    exists <- (||) <$> doesFileExist (identityFile root) <*> doesDirectoryExist (storeDir root)
    if exists then pure (Left (BookExists root)) else action


writeKeys :: KeyStore -> FilePath -> UUID -> RecoveryCode -> UUID -> IO (Either StoreError ())
writeKeys keys root repo code peer = do
    result <- initializeKeys keys repo peer code
    case result of
        Left e -> pure (Left (StoreFailed (detailReason e)))
        Right package -> do
            writeDurably root False (recoveryFile root) (LBS.fromStrict package)
            saveIdentity root (Id repo)
            pure (Right ())


recoverBookKeys :: KeyStore -> FilePath -> UUID -> RecoveryCode -> IO (Either StoreError ())
recoverBookKeys keys root peer code = guarded do
    exists <- doesDirectoryExist root
    if not exists
        then pure (Left (MissingIdentity root))
        else withLock root peer do
            identity <- loadIdentity root
            case identity of
                Right (Just (Id repo)) -> do
                    bytes <- readStrict (recoveryFile root)
                    first (StoreFailed . detailReason) <$> recoverKeys keys repo peer code bytes
                Right Nothing -> pure (Left (MissingIdentity root))
                Left e -> pure (Left e)


{- | DEK/EEK の鍵を更新する（@owl peer rotate-keys@、9.8.4）。
正本をすべて読み込んで検証し、分岐中・完全性の問題がある間は更新しない。
復旧パッケージを作り直して置き換え、Manifest を新しい版で封じ直す（seq は変えない）。
以後の Tx は新しい版で暗号化され、古いオブジェクトは古い版の鍵でそのまま読める。
新しい版の番号を返す。
-}
rotateBookKeys :: KeyStore -> FilePath -> UUID -> RecoveryCode -> IO (Either StoreError Word32)
rotateBookKeys keys root peer code = guarded do
    exists <- doesDirectoryExist root
    if not exists
        then pure (Left (MissingIdentity root))
        else withLock root peer do
            identity <- loadIdentity root
            case identity of
                Left e -> pure (Left e)
                Right Nothing -> pure (Left (MissingIdentity root))
                Right (Just book@(Id repo)) -> do
                    loaded <- loadBook keys root peer
                    case loaded of
                        Left e -> pure (Left e)
                        Right stored
                            | not (null (reportProblems (storedReport stored))) ->
                                pure (Left (Unhealthy (reportProblems (storedReport stored))))
                            | any isDiverged (storedLineage stored) ->
                                pure (Left (StoreFailed DivergedKeyRotationRefused))
                            | otherwise -> do
                                bytes <- readStrict (recoveryFile root)
                                rotated <- rotateKeys keys repo peer code bytes
                                case rotated of
                                    Left e -> pure (Left (StoreFailed (detailReason e)))
                                    Right (version, package) -> do
                                        writeDurably root True (recoveryFile root) (LBS.fromStrict package)
                                        case storedManifest stored of
                                            Just (manifest, _) -> do
                                                objectId <- ($ 0) <$> newIdSupply
                                                _ <- saveManifest keys root book objectId manifest
                                                pure ()
                                            Nothing -> pure ()
                                        pure (Right version)
