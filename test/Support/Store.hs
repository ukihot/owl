-- | 保存のテストの補助：テストの端末と、保存された Tx の数。
module Support.Store
    ( testPeer
    , otherPeer
    , storedTxCount
    , registerTestKeys
    , initializeTestBook
    )
where

import Control.Monad (forM_)
import Crypto.Error (CryptoFailable (..))
import Crypto.Random (getRandomBytes)
import Data.UUID.Types (UUID)
import System.Directory (doesFileExist)

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.UUID.Types qualified as UUID

import Owl.Domain.Book (BookId)
import Owl.Domain.Shared.Id (Id (..))
import Owl.Infrastructure.Crypto.KeyStore
import Owl.Infrastructure.Store.Identity (identityFile)
import Owl.Infrastructure.Store.Initialize (initializeBook)
import Owl.Infrastructure.Store.Object (objectFiles)


testPeer, otherPeer :: UUID
testPeer = UUID.fromWords64 0x0194d0aa5b1e7c3d 0x9e2f1a2b3c4d5e6f
otherPeer = UUID.fromWords64 0x0194d0aa5b1e7c3d 0x9e2f1a2b3c4d5e70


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
        save peer slot key = writeKey repository peer slot key >>= either (fail . show) pure
        ensure peer slot =
            readKey repository peer slot >>= \case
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
            initializeBook root peer (const (pure True)) >>= either (fail . show) pure
