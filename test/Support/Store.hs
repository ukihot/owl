{- | 保存のテストの補助：テストの端末・鍵の置き場と、保存された Tx の数。
テストの鍵はすべてメモリ上の置き場（'testKeys'）に置き、OS の資格情報ストアに触れない。
-}
module Support.Store
    ( testPeer
    , testKeys
    , memoryKeyStore
    , otherPeer
    , storedTxCount
    , registerTestKeys
    , initializeTestBook
    )
where

import Control.Monad (forM_)
import Crypto.Error (CryptoFailable (..))
import Crypto.Random (getRandomBytes)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.UUID.Types (UUID)
import System.Directory (doesFileExist)
import System.IO.Unsafe (unsafePerformIO)

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore
import Infrastructure.Store.Identity (identityFile)
import Infrastructure.Store.Initialize (initializeBook)
import Infrastructure.Store.Object (objectFiles)


testPeer, otherPeer :: UUID
testPeer = UUID.fromWords64 0x0194d0aa5b1e7c3d 0x9e2f1a2b3c4d5e6f
otherPeer = UUID.fromWords64 0x0194d0aa5b1e7c3d 0x9e2f1a2b3c4d5e70


-- | テストの間だけ使う、メモリ上の鍵の置き場。プロセスが終われば消える。
memoryKeyStore :: IO KeyStore
memoryKeyStore = do
    secrets <- newIORef Map.empty
    pure
        KeyStore
            { fetchSecret = \name -> Right . Map.lookup name <$> readIORef secrets
            , storeSecret = \name bytes -> Right <$> atomicModifyIORef' secrets (\m -> (Map.insert name bytes m, ()))
            }


{- | すべてのテストで共有する鍵の置き場。鍵の名前は帳簿の ID（毎回新しい UUID）を含むので、テストの間で混ざらない。
ponytail: テストだけの大域の値。テストごとに置き場を渡すのは、呼び出しの数に見合わない。
-}
testKeys :: KeyStore
testKeys = unsafePerformIO memoryKeyStore
{-# NOINLINE testKeys #-}


-- | 保存オブジェクト（Phase 5 では Tx だけ）の数。
storedTxCount :: FilePath -> IO Int
storedTxCount root = length <$> objectFiles root


-- | 既存の決定的な履歴を複数の端末で再生するためのテスト専用鍵。
registerTestKeys :: BookId -> IO ()
registerTestKeys (Id repository) = do
    let
        peers = [testPeer, otherPeer]
    dek <- ensure testPeer (DataKey 1)
    forM_ peers \peer -> do
        save peer (DataKey 1) dek
        forM_ peers \author -> do
            seed <- ensure author SigningKey
            CryptoPassed secret <- pure (Ed.secretKey seed)
            save peer (TrustedSigner author 1) (BA.convert (Ed.toPublic secret))
    where
        save peer slot key = writeKey testKeys repository peer slot key >>= either (fail . show) pure
        ensure peer slot =
            readKey testKeys repository peer slot >>= \case
                Left e -> fail (show e)
                Right (Just key) -> pure key
                Right Nothing -> do
                    key <- getRandomBytes 32
                    save peer slot key
                    pure key


initializeTestBook :: UUID -> FilePath -> IO ()
initializeTestBook peer root = do
    exists <- doesFileExist (identityFile root)
    if exists
        then pure ()
        else
            initializeBook testKeys root peer (const (pure True)) >>= either (fail . show) pure
