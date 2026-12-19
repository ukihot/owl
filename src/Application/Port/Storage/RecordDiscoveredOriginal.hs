module Application.Port.Storage.RecordDiscoveredOriginal
    ( RecordDiscoveredOriginalRequest (..)
    )
where

import Data.Text (Text)

import Domain.Evidence (ContentHash, EvidenceId)

import Domain.Storage qualified as S


{- | 探索・複製で見つけた原本の所在と検証（6.21.5・9.12）。
保存先は登録済みのものを指し、所在と検証を同じ Tx で記録する。
-}
data RecordDiscoveredOriginalRequest = RecordDiscoveredOriginalRequest {
    discoveredEvidence :: EvidenceId
    , discoveredStorage :: S.StorageId
    , discoveredLocator :: S.SealedLocator
    , discoveredCustodian :: Text
    , discoveredExpected :: ContentHash
    , discoveredObserved :: ContentHash
    }
