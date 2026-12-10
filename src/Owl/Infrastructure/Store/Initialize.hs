-- | 新規帳簿の鍵の初期化と復旧パッケージの保管。
module Owl.Infrastructure.Store.Initialize
    ( initializeBook
    , initializeBookAs
    , initializeBookWith
    , recoverBookKeys
    , recoveryFile
    )
where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))

import Data.ByteString.Lazy qualified as LBS

import Owl.Domain.Shared.Id (Id (..))
import Owl.Infrastructure.Crypto.Recovery
import Owl.Infrastructure.IdGen (newIdSupply)
import Owl.Infrastructure.Store.Identity
import Owl.Infrastructure.Store.Layout


recoveryFile :: FilePath -> FilePath
recoveryFile root = storeDir root </> "recovery" </> "initial.owl"


initializeBook :: FilePath -> UUID -> (RecoveryCode -> IO Bool) -> IO (Either StoreError ())
initializeBook root peer confirm = do
    repo <- ($ 0) <$> newIdSupply
    initializeBookAs root repo peer confirm


initializeBookAs
    :: FilePath -> UUID -> UUID -> (RecoveryCode -> IO Bool) -> IO (Either StoreError ())
initializeBookAs root repo peer confirm = guarded $ withLock root peer do
    requireEmpty root
    code <- newRecoveryCode
    confirmed <- confirm code
    if not confirmed
        then pure (Left (StoreFailed "復旧コードを確認できなかった"))
        else writeKeys root repo code peer


-- | 利用者が書き留めたと確かめた復旧コードで、新しい帳簿の鍵を作る（画面で確かめた後。9.8.5）。
initializeBookWith :: FilePath -> UUID -> RecoveryCode -> IO (Either StoreError ())
initializeBookWith root peer code = do
    repo <- ($ 0) <$> newIdSupply
    guarded $ withLock root peer do
        requireEmpty root
        writeKeys root repo code peer


requireEmpty :: FilePath -> IO ()
requireEmpty root = do
    entries <- listDirectory root
    unless (all (== ".owl") entries) (fail "新しい帳簿には空のフォルダが必要")


writeKeys :: FilePath -> UUID -> RecoveryCode -> UUID -> IO (Either StoreError ())
writeKeys root repo code peer = do
    result <- initializeKeys repo peer code
    case result of
        Left e -> pure (Left (StoreFailed e))
        Right package -> do
            writeDurably root False (recoveryFile root) (LBS.fromStrict package)
            saveIdentity root (Id repo)
            pure (Right ())


recoverBookKeys :: FilePath -> UUID -> RecoveryCode -> IO (Either StoreError ())
recoverBookKeys root peer code = guarded do
    exists <- doesDirectoryExist root
    if not exists
        then pure (Left (MissingIdentity root))
        else withLock root peer do
            identity <- loadIdentity root
            case identity of
                Right (Just (Id repo)) -> do
                    bytes <- readStrict (recoveryFile root)
                    first StoreFailed <$> recoverKeys repo peer code bytes
                Right Nothing -> pure (Left (MissingIdentity root))
                Left e -> pure (Left e)
