{- | 基盤が検証したパスキーの事実（設計書 6.25.10）。

'PasskeyAssertion' は「この組織の RP ID で、この公開鍵の秘密鍵を持つ認証器が、このチャレンジに署名した」という
検証済みの事実を表す。作れるのは、署名を実際に検証した基盤（'Infrastructure.Passkey'）だけである。
このモジュールを import してよいのは 'Domain.Actor.Approval'（型を抽象的に再公開する）・'Infrastructure.Passkey'・テストだけで、
@Domain.Actor.BoundarySpec@ が検査する。他のモジュールは 'Domain.Actor.Approval' の取り出し関数で読むだけで、値を作れない。

フィールドを公開するとレコード更新の構文で値を作り替えられるので、構成子は位置引数にし、読む関数を別に置く。
-}
module Domain.Actor.Assertion
    ( PasskeyAssertion (..)
    , assertedOrganization
    , assertedKey
    , assertedChallenge
    , assertedUserVerified
    , assertedEvidence
    , assertedCredential
    )
where

import Domain.Actor.Registry
import Domain.Shared.Digest (Digest, HashPurpose)


-- | 組織・署名を検証した公開鍵・チャレンジ・利用者の確認（UV）・記録に残す証拠。
data PasskeyAssertion (p :: HashPurpose)
    = PasskeyAssertion OrganizationId PasskeyPublicKey (Digest p) Bool PasskeyEvidence
    deriving stock (Eq, Show)


assertedOrganization :: PasskeyAssertion p -> OrganizationId
assertedOrganization (PasskeyAssertion o _ _ _ _) = o


assertedKey :: PasskeyAssertion p -> PasskeyPublicKey
assertedKey (PasskeyAssertion _ k _ _ _) = k


assertedChallenge :: PasskeyAssertion p -> Digest p
assertedChallenge (PasskeyAssertion _ _ d _ _) = d


assertedUserVerified :: PasskeyAssertion p -> Bool
assertedUserVerified (PasskeyAssertion _ _ _ uv _) = uv


assertedEvidence :: PasskeyAssertion p -> PasskeyEvidence
assertedEvidence (PasskeyAssertion _ _ _ _ ev) = ev


assertedCredential :: PasskeyAssertion p -> CredentialId
assertedCredential = evidenceCredential . assertedEvidence
