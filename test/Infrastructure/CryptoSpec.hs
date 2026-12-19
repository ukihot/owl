module Infrastructure.CryptoSpec (spec) where

import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Value (..), object, (.=))
import Data.Bits (xor)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Word (Word32)
import Test.Hspec
import Test.QuickCheck
    ( Gen
    , checkCoverage
    , chooseInt
    , counterexample
    , cover
    , elements
    , forAll
    , ioProperty
    , property
    , vectorOf
    , (.&&.)
    , (===)
    )

import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Infrastructure.Crypto

import Infrastructure.Crypto.Envelope qualified as Envelope


hex :: ByteString -> IO ByteString
hex = either fail pure . convertFromBase Base16


-- | 任意のバイト列（長さは上限つき）。
genBytes :: Int -> Gen ByteString
genBytes limit = do
    count <- chooseInt (0, limit)
    BS.pack . map fromIntegral <$> vectorOf count (chooseInt (0, 255))


genKey :: Gen ByteString
genKey = BS.pack . map fromIntegral <$> vectorOf 32 (chooseInt (0, 255))


-- | 指定した位置の 1 ビットを反転する。範囲外なら先頭を反転する。
flipBitAt :: Int -> ByteString -> ByteString
flipBitAt position bytes
    | BS.null bytes = BS.singleton 1
    | otherwise =
        let
            (byteIndex, bitIndex) = (abs position `mod` BS.length bytes, abs position `mod` 8)
            (prefix, suffix) = BS.splitAt byteIndex bytes
        in
            case BS.uncons suffix of
                Nothing -> bytes
                Just (byte, rest) -> prefix <> BS.cons (byte `xor` (2 ^ bitIndex)) rest


-- | 見出しの中の文字列を、同じ長さの別の文字列に置き換える。
replaceOnce :: ByteString -> ByteString -> ByteString -> ByteString
replaceOnce needle replacement bytes = case BS.breakSubstring needle bytes of
    (prefix, rest)
        | BS.null rest -> bytes
        | otherwise -> prefix <> replacement <> BS.drop (BS.length needle) rest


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

    it "P-20 DR-050 opens exactly the sealed plaintext and rejects every tampering" $
        checkCoverage $
            forAll genKey \keyBytes ->
                forAll (genBytes 32) \aad ->
                    forAll (genBytes 64) \plaintext ->
                        forAll (elements [0, 0, 1, 2, 3, 4, 5 :: Int]) \mutation ->
                            forAll (chooseInt (0, 4096)) \position -> ioProperty do
                                let
                                    key = BA.convert keyBytes
                                sealed <- seal key aad plaintext
                                pure case sealed of
                                    Left reason -> counterexample reason (property False)
                                    Right (nonce, ciphertext) ->
                                        let
                                            result = case mutation of
                                                0 -> open key nonce aad ciphertext
                                                1 -> open key nonce aad (flipBitAt position ciphertext)
                                                2 -> open key (flipBitAt position nonce) aad ciphertext
                                                3 -> open key nonce (aad <> "!") ciphertext
                                                4 -> open (BA.convert (flipBitAt 0 keyBytes)) nonce aad ciphertext
                                                _ -> open key nonce aad (BS.drop 1 ciphertext)
                                        in
                                            cover 20 (mutation == 0) "untampered"
                                                $ cover 50 (mutation /= 0) "tampered"
                                                $ if mutation == 0
                                                    then result === Right plaintext
                                                    else isLeft result === True
    it "P-20 DR-051 verifies exactly the signed kind and body and rejects every substitution" $
        checkCoverage $
            forAll genKey \seed ->
                forAll (elements ["Tx", "Manifest", "Attestation", "KeyEnvelope"]) \kind ->
                    forAll (chooseInt (-1000000, 1000000)) \amount ->
                        forAll (elements [0, 0, 1, 2, 3, 4 :: Int]) \mutation ->
                            forAll (chooseInt (0, 4096)) \position ->
                                case Ed.secretKey seed of
                                    CryptoFailed _ -> property False
                                    CryptoPassed secret ->
                                        let
                                            body = object ["amount" .= amount, "note" .= ("摘要" :: T.Text)]
                                            otherBody = object ["amount" .= (amount + 1), "note" .= ("摘要" :: T.Text)]
                                            otherKind = if kind == "Tx" then "Manifest" else "Tx"
                                        in
                                            case signBody secret kind body of
                                                Left reason -> counterexample reason (property False)
                                                Right signature ->
                                                    let
                                                        result = case mutation of
                                                            0 -> verifyBody (Ed.toPublic secret) kind body signature
                                                            1 -> case Ed.secretKey (flipBitAt 0 seed) of
                                                                CryptoPassed other ->
                                                                    verifyBody (Ed.toPublic other) kind body signature
                                                                CryptoFailed _ -> Left "鍵"
                                                            2 -> verifyBody (Ed.toPublic secret) otherKind body signature
                                                            3 -> verifyBody (Ed.toPublic secret) kind otherBody signature
                                                            _ ->
                                                                verifyBody
                                                                    (Ed.toPublic secret)
                                                                    kind
                                                                    body
                                                                    (flipBitAt position signature)
                                                    in
                                                        cover 20 (mutation == 0) "untampered"
                                                            $ cover 50 (mutation /= 0) "substituted"
                                                            $ if mutation == 0
                                                                then result === Right ()
                                                                else isLeft result === True
    it "P-20 NFR-SEC-010 unwraps exactly for the bound recipient, repository, purpose and version" $
        checkCoverage $
            forAll (chooseInt (1, 100000)) \n ->
                forAll (elements [DEK, EEK]) \purpose ->
                    forAll (chooseInt (1, 1000)) \version ->
                        forAll genKey \rawBytes ->
                            forAll (elements [0, 0, 1, 2, 3, 4, 5, 6, 7 :: Int]) \mutation ->
                                forAll (chooseInt (0, 4096)) \position -> ioProperty do
                                    recipient <- X25519.generateSecretKey
                                    other <- X25519.generateSecretKey
                                    let
                                        repo = UUID.fromWords (fromIntegral n) 2 3 4
                                        peer = UUID.fromWords 5 6 7 (fromIntegral n)
                                        target = WrapTarget repo purpose (fromIntegral version :: Word32) peer
                                        raw = BA.convert rawBytes
                                        flippedPurpose = case purpose of DEK -> EEK; EEK -> DEK
                                    wrapped <- wrapKey (X25519.toPublic recipient) target raw
                                    shortRaw <- wrapKey (X25519.toPublic recipient) target (BA.convert (BS.take 31 rawBytes))
                                    pure case wrapped of
                                        Left reason -> counterexample reason (property False)
                                        Right (WrappedKey ephemeral nonce ciphertext) ->
                                            let
                                                attempt key t w = unwrapKey key t w
                                                original = WrappedKey ephemeral nonce ciphertext
                                                result = case mutation of
                                                    0 -> attempt recipient target original
                                                    1 -> attempt other target original
                                                    2 -> attempt recipient (WrapTarget repo flippedPurpose (fromIntegral version) peer) original
                                                    3 -> attempt recipient (WrapTarget repo purpose (fromIntegral version + 1) peer) original
                                                    4 -> attempt recipient (WrapTarget peer purpose (fromIntegral version) peer) original
                                                    5 -> attempt recipient (WrapTarget repo purpose (fromIntegral version) repo) original
                                                    6 -> attempt recipient target (WrappedKey ephemeral (flipBitAt position nonce) ciphertext)
                                                    _ -> attempt recipient target (WrappedKey ephemeral nonce (flipBitAt position ciphertext))
                                            in
                                                cover 15 (mutation == 0) "bound recipient"
                                                    $ cover 60 (mutation /= 0) "wrong binding or tampered"
                                                    $ (isLeft shortRaw === True)
                                                        .&&. if mutation == 0
                                                            then (result == Right raw) === True
                                                            else isLeft result === True
    it "P-20 DR-050 DR-051 rejects a non-canonical or unsupported Envelope header and any truncation" $
        checkCoverage $
            forAll (chooseInt (0, 1000000)) \amount ->
                forAll (chooseInt (1, 9)) \keyVersion ->
                    forAll (elements [0, 0, 1, 2, 3, 4, 5, 6, 7 :: Int]) \mutation -> ioProperty do
                        secret <- Ed.generateSecretKey
                        let
                            key = BA.convert (BS.replicate 32 7)
                            repo = UUID.fromWords 1 2 3 4
                            identifier = UUID.fromWords 5 6 7 8
                            body =
                                object
                                    [ "peer" .= identifier
                                    , "epoch" .= (1 :: Int)
                                    , "amount" .= amount
                                    ]
                            verify bytes = do
                                (_, _, check) <- Envelope.authenticateObject repo (Just identifier) key bytes
                                check (Ed.toPublic secret)
                        bytes <-
                            Envelope.encryptObject
                                (Envelope.Header identifier repo (fromIntegral keyVersion))
                                key
                                secret
                                "Tx"
                                body
                                >>= either fail pure
                        let
                            mutated = case mutation of
                                0 -> bytes
                                1 -> replaceOnce "\"format\":2" "\"format\":3" bytes
                                2 -> replaceOnce "xchacha20poly1305/1" "xchacha20poly1305/2" bytes
                                3 -> replaceOnce "\"kind\":\"DEK\"" "\"kind\":\"EEK\"" bytes
                                4 -> replaceOnce ("\"version\":" <> BS.pack [48 + fromIntegral keyVersion]) "\"version\":0" bytes
                                5 -> replaceOnce "OWLOBJ\n{" "OWLOBJ\n{ " bytes
                                6 -> BS.dropEnd 1 bytes
                                _ -> bytes <> "x"
                        pure
                            $ cover 15 (mutation == 0) "canonical envelope"
                            $ cover 60 (mutation /= 0) "broken header or length"
                            $ if mutation == 0
                                then verify mutated === Right ("Tx", body)
                                else isLeft (verify mutated) === True
