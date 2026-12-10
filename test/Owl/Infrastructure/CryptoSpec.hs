module Owl.Infrastructure.CryptoSpec (spec) where

import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Value (..), object, (.=))
import Data.Bits (xor)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Test.Hspec
import Test.QuickCheck (chooseInt, forAll, ioProperty, property)

import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.UUID.Types qualified as UUID

import Owl.Infrastructure.Crypto

import Owl.Infrastructure.Crypto.Envelope qualified as Envelope


hex :: ByteString -> IO ByteString
hex = either fail pure . convertFromBase Base16


spec :: Spec
spec = describe "保存オブジェクトの暗号" do
    it "CR1 opens the XChaCha20-Poly1305 vector from draft-irtf-cfrg-xchacha-03 A.3.1" do
        let
            key = BA.convert (BS.pack [0x80 .. 0x9f])
            nonce = BS.pack [0x40 .. 0x57]
        aad <- hex "50515253c0c1c2c3c4c5c6c7"
        ciphertext <-
            hex
                ( "bd6d179d3e83d43b9576579493c0e939572a1700252bfaccbed2902c21396cbb"
                    <> "731c7f1b0b4aa6440bf3a82f4eda7e39ae64c6708c54c216cb96b72e1213b452"
                    <> "2f8c9ba40db5d945b11b69b982c1bb9e3f3fac2bc369488f76b2383565d3fff9"
                    <> "21f9664c97637da9768812f615c68b13b52ec0875924c1c7987947deafd8780acf49"
                )
        open key nonce aad ciphertext
            `shouldBe` Right
                "Ladies and Gentlemen of the class of '99: If I could offer you only one tip for the future, sunscreen would be it."
    it "CR1 authenticates the key, nonce, repository header and complete ciphertext" do
        let
            key = BA.convert (BS.replicate 32 1)
        Right (nonce, ciphertext) <- seal key "repository A" "payload"
        open key nonce "repository A" ciphertext `shouldBe` Right "payload"
        open (BA.convert (BS.replicate 32 2)) nonce "repository A" ciphertext `shouldSatisfy` isLeft
        case BS.uncons nonce of
            Nothing -> expectationFailure "nonce が空"
            Just (firstByte, rest) ->
                open key (BS.cons (firstByte `xor` 1) rest) "repository A" ciphertext `shouldSatisfy` isLeft
        open key nonce "repository B" ciphertext `shouldSatisfy` isLeft
        open key nonce "repository A" (BS.drop 1 ciphertext) `shouldSatisfy` isLeft
    it "CR1 DR-051 binds the Ed25519 signature to its kind, signer and canonical body" do
        CryptoPassed key <- pure (Ed.secretKey (BS.replicate 32 1))
        CryptoPassed other <- pure (Ed.secretKey (BS.replicate 32 2))
        let
            body = object ["amount" .= String "10000"]
        case signBody key "Tx" body of
            Left reason -> expectationFailure reason
            Right signature -> do
                verifyBody (Ed.toPublic key) "Tx" body signature `shouldBe` Right ()
                verifyBody (Ed.toPublic other) "Tx" body signature `shouldSatisfy` isLeft
                verifyBody (Ed.toPublic key) "Manifest" body signature `shouldSatisfy` isLeft
                verifyBody (Ed.toPublic key) "Tx" Null signature `shouldSatisfy` isLeft
                signBody key "Tx" (Number 9007199254740992) `shouldSatisfy` isLeft
    it "NFR-SEC-010 binds the wrapped key to the recipient, repository, key purpose and version" do
        private <- X25519.generateSecretKey
        other <- X25519.generateSecretKey
        let
            repo = UUID.fromWords 1 2 3 4
            peer = UUID.fromWords 5 6 7 8
            target = WrapTarget repo DEK 1 peer
            raw = BA.convert (BS.replicate 32 7)
        Right wrapped <- wrapKey (X25519.toPublic private) target raw
        (unwrapKey private target wrapped == Right raw) `shouldBe` True
        isLeft (unwrapKey other target wrapped) `shouldBe` True
        mapM_
            (\changed -> isLeft (unwrapKey private changed wrapped) `shouldBe` True)
            [ WrapTarget repo EEK 1 peer
            , WrapTarget repo DEK 2 peer
            , WrapTarget peer DEK 1 peer
            , WrapTarget repo DEK 1 repo
            ]
    it "T6-02 derives a salt-specific 256-bit recovery key with Argon2id" do
        let
            password = BA.convert ("test recovery words" :: ByteString)
            salt = BS.replicate 16 0
        case deriveRecoveryKey password salt of
            Left reason -> expectationFailure reason
            Right key -> do
                BA.length key `shouldBe` 32
                (deriveRecoveryKey password (BS.replicate 16 1) == Right key) `shouldBe` False
    it "P-20 rejects a one-bit change at an arbitrary position in a signed Envelope" $
        property $
            forAll (chooseInt (0, 1024)) $ \amount -> ioProperty do
                secret <- Ed.generateSecretKey
                let
                    key = BA.convert (BS.replicate 32 7)
                    repo = UUID.fromWords 1 2 3 4
                    identifier = UUID.fromWords 5 6 7 8
                    body = object ["peer" .= identifier, "epoch" .= (1 :: Int), "amount" .= show amount]
                    verify expectedRepo expectedId bytes = do
                        (_, _, check) <- Envelope.authenticateObject expectedRepo (Just expectedId) key bytes
                        check (Ed.toPublic secret)
                bytes <-
                    Envelope.encryptObject (Envelope.Header identifier repo 1) key secret "Tx" body >>= either fail pure
                verify repo identifier bytes `shouldBe` Right ("Tx", body)
                verify identifier identifier bytes `shouldSatisfy` isLeft
                verify repo repo bytes `shouldSatisfy` isLeft
                pure $ forAll (chooseInt (0, 8 * BS.length bytes - 1)) $ \position ->
                    let
                        (byteIndex, bitIndex) = position `divMod` 8
                        (prefix, suffix) = BS.splitAt byteIndex bytes
                    in
                        case BS.uncons suffix of
                            Nothing -> False
                            Just (byte, rest) ->
                                isLeft (verify repo identifier (prefix <> BS.cons (byte `xor` (2 ^ bitIndex)) rest))
