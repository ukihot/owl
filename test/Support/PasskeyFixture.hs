{- | テスト用のパスキー（固定の秘密鍵で本物の形の証拠を作る）。

実機のスマートフォンは使えないので、認証器のふりをして
RP ID・UV・ES256 署名が本物と同じ形の証拠を作る。検証は本物の経路を通る。
-}
module Support.PasskeyFixture
    ( testScalar
    , otherScalar
    , publicKeyFor
    , testPublicKey
    , testCredentialId
    , makeEvidence
    , makeEvidenceFor
    )
where

import Crypto.PubKey.ECC.Prim (pointMul)
import Crypto.PubKey.ECC.Types
    ( CurveName (SEC_p256r1)
    , Point (..)
    , common_curve
    , ecc_g
    , getCurveByName
    )
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertToBase)
import Data.Maybe (fromJust)
import Hasskey (rpIdText)

import Crypto.Hash qualified as Hash
import Crypto.PubKey.ECC.ECDSA qualified as ECDSA
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Text.Encoding qualified as TE

import Domain.Actor.Registry
    ( CredentialId
    , OrganizationId
    , PasskeyEvidence (..)
    , PasskeyPublicKey
    , mkCredentialId
    , mkPasskeyPublicKey
    )
import Domain.Shared.Digest (Digest)
import Domain.Shared.Id (Id (..))
import Infrastructure.Passkey (digestChallenge, organizationRPId)


testScalar :: Integer
testScalar = scalarOf 0x44


otherScalar :: Integer
otherScalar = scalarOf 0x55


scalarOf :: Int -> Integer
scalarOf byte =
    BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 (BS.replicate 32 (fromIntegral byte))


publicKeyFor :: Integer -> PasskeyPublicKey
publicKeyFor scalar =
    case pointMul curve scalar (ecc_g (common_curve curve)) of
        Point x y ->
            fromJust
                ( mkPasskeyPublicKey
                    (BS.cons 0x04 (integerBytes x <> integerBytes y))
                )
        PointO -> error "public key fixture"
    where
        curve = getCurveByName SEC_p256r1
        integerBytes n =
            BS.pack [fromIntegral (n `div` 256 ^ i) | i <- [31, 30 .. 0 :: Int]]


testPublicKey :: PasskeyPublicKey
testPublicKey = publicKeyFor testScalar


testCredentialId :: CredentialId
testCredentialId = fromJust (mkCredentialId "test-credential")


makeEvidence :: OrganizationId -> Digest p -> Bool -> IO PasskeyEvidence
makeEvidence = makeEvidenceFor testScalar testCredentialId


makeEvidenceFor
    :: Integer -> CredentialId -> OrganizationId -> Digest p -> Bool -> IO PasskeyEvidence
makeEvidenceFor scalar credential org digest userVerified = do
    rpId <- either (fail . show) pure (organizationRPId (uuidOf org))
    let
        challenge = digestChallenge digest
        clientData =
            "{\"type\":\"webauthn.get\",\"challenge\":\""
                <> convertToBase Base64URLUnpadded challenge
                <> "\",\"origin\":\"hasskey:"
                <> TE.encodeUtf8 (rpIdText rpId)
                <> "\",\"crossOrigin\":false}"
        flags = if userVerified then 0x05 else 0x01
        authData =
            BA.convert (Hash.hashWith Hash.SHA256 (TE.encodeUtf8 (rpIdText rpId)))
                <> BS.pack [flags, 0, 0, 0, 0]
        signed = authData <> BA.convert (Hash.hashWith Hash.SHA256 clientData)
    ECDSA.Signature r s <-
        ECDSA.sign
            (ECDSA.PrivateKey (getCurveByName SEC_p256r1) scalar)
            Hash.SHA256
            signed
    pure (PasskeyEvidence credential authData clientData (derSignature r s))
    where
        uuidOf (Id uuid) = uuid
        derSignature r s =
            let
                body = derInteger r <> derInteger s
            in
                BS.pack [0x30, fromIntegral (BS.length body)] <> body
        derInteger n =
            let
                bytes = dropWhile (== 0) [fromIntegral (n `div` 256 ^ i) | i <- [31, 30 .. 0 :: Int]]
                content = case bytes of
                    b : _ | b >= 0x80 -> 0 : bytes
                    _ -> bytes
            in
                BS.pack ([0x02, fromIntegral (length content)] <> content)
