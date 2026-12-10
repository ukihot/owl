-- | 保存のテストの補助：テストの端末と、保存された Tx の数。
module Support.Store
    ( testPeer
    , otherPeer
    , storedTxCount
    )
where

import Data.UUID.Types (UUID)

import Data.UUID.Types qualified as UUID

import Owl.Infrastructure.Store.Object (objectFiles)


testPeer, otherPeer :: UUID
testPeer = UUID.fromWords64 0x0194d0aa5b1e7c3d 0x9e2f1a2b3c4d5e6f
otherPeer = UUID.fromWords64 0x0194d0aa5b1e7c3d 0x9e2f1a2b3c4d5e70


-- | 保存オブジェクト（Phase 5 では Tx だけ）の数。
storedTxCount :: FilePath -> IO Int
storedTxCount root = length <$> objectFiles root
