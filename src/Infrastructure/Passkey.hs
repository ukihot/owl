{- | 利用者の本人確認（6.25.8、DEC-036）。hasskey を使う唯一の入口。

組織の RP ID は組織の識別子から導く（6.25.1）。正本にある識別子なので、
すべての端末が同じ値を得る。hasskey の realm ファイルは使わない。
-}
module Infrastructure.Passkey
    ( organizationRPId
    )
where

import Data.UUID.Types (UUID)
import Hasskey (RPId)
import Hasskey.Realm (RealmError, mkLocalRealm, realmRPId)

import Data.UUID.Types qualified as UUID


-- | @owl.\<組織 ID\>.hasskey.invalid@
organizationRPId :: UUID -> Either RealmError RPId
organizationRPId = fmap realmRPId . mkLocalRealm "owl" . UUID.toText
