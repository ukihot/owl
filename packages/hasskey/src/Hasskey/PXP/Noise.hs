{- | The client-platform (initiator) side of the PXP 1.0 WD §6.2 handshake,
Noise_KNpsk0_P256_AESGCM_SHA256, and the post-handshake message cipher.

Where the WD leaves details to its reference code, this follows Chromium
(device/fido/cable/noise.cc, v2_handshake.cc): prologue byte 1, the static
key mixed as an uncompressed X9.62 point, the handshake AEAD nonce as a
big-endian counter in the first four bytes, and the first Split output as
the initiator's write key.

Everything here is pure; the ephemeral key is an argument so that the
handshake can be checked against fixed vectors.
-}
module Hasskey.PXP.Noise
    ( NoiseError (..)
    , Initiator
    , Crypter
    , HandshakeHash (..)
    , p256X962Length
    , initiateHandshake
    , completeHandshake
    , encryptMessage
    , decryptMessage
    , stripPadding
    , uncompressedPoint
    )
where

import Crypto.Cipher.AES (AES256)
import Crypto.Cipher.Types
    ( AEAD
    , AEADMode (AEAD_GCM)
    , AuthTag (..)
    , aeadInit
    , aeadSimpleDecrypt
    , aeadSimpleEncrypt
    , cipherInit
    )
import Crypto.Error (CryptoFailable (..))
import Crypto.Hash (SHA256 (..), hashWith)
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import Data.Word (Word32)

import Crypto.KDF.HKDF qualified as HKDF
import Crypto.PubKey.ECC.P256 qualified as P256
import Data.ByteString qualified as BS


-- | Handshake and message-cipher failures. All of them end the session.
data NoiseError
    = InvalidPSKLength Int
    | InvalidHandshakeResponseLength Int
    | InvalidPeerPoint
    | HandshakeAuthenticationFailed
    | HandshakePayloadNotEmpty
    | MessageAuthenticationFailed
    | InvalidMessagePadding
    | SequenceExhausted
    | CipherInitializationFailed
    deriving stock (Eq, Show)


-- | The final handshake hash, later used for linking (§6.2 update message).
newtype HandshakeHash = HandshakeHash ByteString
    deriving stock (Eq, Show)


-- | State between sending the initial message and reading the response.
data Initiator = Initiator {
    initiatorChainingKey :: !ByteString
    , initiatorHash :: !ByteString
    , initiatorEphemeral :: !P256.Scalar
    , initiatorIdentity :: !P256.Scalar
    }


-- | Per-direction keys and counters of the post-handshake channel.
data Crypter = Crypter {
    crypterReadKey :: !ByteString
    , crypterWriteKey :: !ByteString
    , crypterReadSequence :: !Word32
    , crypterWriteSequence :: !Word32
    }


-- | Length of an uncompressed X9.62 P-256 point.
p256X962Length :: Int
p256X962Length = 65


protocolName :: ByteString
protocolName = "Noise_KNpsk0_P256_AESGCM_SHA256"


{- | Build the initial message: the ephemeral point followed by the
encryption of an empty payload. The identity key is the QR key pair.
-}
initiateHandshake
    :: P256.Scalar
    -- ^ QR identity private key
    -> ByteString
    -- ^ PSK (32 bytes)
    -> P256.Scalar
    -- ^ fresh ephemeral private key
    -> Either NoiseError (ByteString, Initiator)
initiateHandshake identity psk ephemeral
    | BS.length psk /= 32 = Left (InvalidPSKLength (BS.length psk))
    | otherwise = do
        let
            initial = protocolName <> BS.replicate (32 - BS.length protocolName) 0
            h0 = mixHash initial (BS.singleton 1)
            h1 = mixHash h0 (uncompressedPoint (P256.toPoint identity))
            -- The PSK key is replaced by MixKey(e) before any encryption.
            (ck1, h2, _) = mixKeyAndHash initial h1 psk
            ephemeralPoint = uncompressedPoint (P256.toPoint ephemeral)
            h3 = mixHash h2 ephemeralPoint
            (ck2, k2) = mixKey ck1 ephemeralPoint
        ciphertext <- seal k2 (handshakeNonce 0) h3 BS.empty
        let
            h4 = mixHash h3 ciphertext
        pure
            ( ephemeralPoint <> ciphertext
            , Initiator {
                initiatorChainingKey = ck2
                , initiatorHash = h4
                , initiatorEphemeral = ephemeral
                , initiatorIdentity = identity
                }
            )


-- | Process the responder's message and derive the transport keys.
completeHandshake
    :: Initiator -> ByteString -> Either NoiseError (Crypter, HandshakeHash)
completeHandshake
    Initiator {
        initiatorChainingKey
        , initiatorHash
        , initiatorEphemeral
        , initiatorIdentity
        }
    response
        | BS.length response /= p256X962Length + 16 =
            Left (InvalidHandshakeResponseLength (BS.length response))
        | otherwise = do
            let
                (peerBytes, ciphertext) = BS.splitAt p256X962Length response
            peer <- parsePoint peerBytes
            let
                h1 = mixHash initiatorHash peerBytes
                (ck1, _) = mixKey initiatorChainingKey peerBytes
                (ck2, _) = mixKey ck1 (P256.pointDh initiatorEphemeral peer)
                (ck3, k3) = mixKey ck2 (P256.pointDh initiatorIdentity peer)
            plaintext <-
                maybe (Left HandshakeAuthenticationFailed) Right
                    =<< open k3 (handshakeNonce 0) h1 ciphertext
            if not (BS.null plaintext)
                then Left HandshakePayloadNotEmpty
                else do
                    let
                        h2 = mixHash h1 ciphertext
                        (writeKey, readKey) = hkdf2 ck3 BS.empty
                    pure
                        ( Crypter {
                            crypterReadKey = readKey
                            , crypterWriteKey = writeKey
                            , crypterReadSequence = 0
                            , crypterWriteSequence = 0
                            }
                        , HandshakeHash h2
                        )


-- | Pad to a multiple of 32 bytes (§6.2) and encrypt with the write key.
encryptMessage :: Crypter -> ByteString -> Either NoiseError (ByteString, Crypter)
encryptMessage crypter message = do
    sequenceNumber <- nextSequence (crypterWriteSequence crypter)
    let
        extra = 32 - BS.length message `mod` 32
        padded =
            message
                <> BS.replicate (extra - 1) 0
                <> BS.singleton (fromIntegral (extra - 1))
    ciphertext <-
        seal (crypterWriteKey crypter) (transportNonce sequenceNumber) BS.empty padded
    pure (ciphertext, crypter {crypterWriteSequence = sequenceNumber + 1})


-- | Decrypt with the read key and strip the padding.
decryptMessage :: Crypter -> ByteString -> Either NoiseError (ByteString, Crypter)
decryptMessage crypter ciphertext = do
    sequenceNumber <- nextSequence (crypterReadSequence crypter)
    padded <-
        maybe (Left MessageAuthenticationFailed) Right
            =<< open (crypterReadKey crypter) (transportNonce sequenceNumber) BS.empty ciphertext
    message <- stripPadding padded
    pure (message, crypter {crypterReadSequence = sequenceNumber + 1})


{- | Strip §6.2 padding, strictly: the padded plaintext is a non-empty
multiple of 32 bytes, the last byte is a padding length under 32, and
every padding byte before it is zero. Anything else is
'InvalidMessagePadding', even if the AEAD tag verified: a peer that pads
differently is not speaking this protocol.
-}
stripPadding :: ByteString -> Either NoiseError ByteString
stripPadding padded = case BS.unsnoc padded of
    Just (body, paddingLength)
        | not (BS.null padded)
        , BS.length padded `mod` 32 == 0
        , paddingLength < 32
        , fromIntegral paddingLength <= BS.length body
        , BS.all (== 0) (BS.drop (BS.length body - fromIntegral paddingLength) body) ->
            Right (BS.take (BS.length body - fromIntegral paddingLength) body)
    _ -> Left InvalidMessagePadding


-- | Chromium stops at 2^24 - 1; the WD allows terminating beyond 24 bits.
nextSequence :: Word32 -> Either NoiseError Word32
nextSequence sequenceNumber
    | sequenceNumber >= 0xffffff = Left SequenceExhausted
    | otherwise = Right sequenceNumber


-- | X9.62 uncompressed encoding: 0x04 || X || Y.
uncompressedPoint :: P256.Point -> ByteString
uncompressedPoint point = BS.cons 4 (P256.pointToBinary point)


parsePoint :: ByteString -> Either NoiseError P256.Point
parsePoint bytes = case BS.uncons bytes of
    Just (4, coordinates) -> case P256.pointFromBinary coordinates of
        CryptoPassed point -> Right point
        CryptoFailed _ -> Left InvalidPeerPoint
    _ -> Left InvalidPeerPoint


mixHash :: ByteString -> ByteString -> ByteString
mixHash h input = convert (hashWith SHA256 (h <> input))


mixKey :: ByteString -> ByteString -> (ByteString, ByteString)
mixKey = hkdf2


mixKeyAndHash
    :: ByteString -> ByteString -> ByteString -> (ByteString, ByteString, ByteString)
mixKeyAndHash chainingKey h input =
    let
        output = hkdf chainingKey input 96
        (newChainingKey, rest) = BS.splitAt 32 output
        (hashInput, key) = BS.splitAt 32 rest
    in
        (newChainingKey, mixHash h hashInput, key)


hkdf2 :: ByteString -> ByteString -> (ByteString, ByteString)
hkdf2 chainingKey input = BS.splitAt 32 (hkdf chainingKey input 64)


hkdf :: ByteString -> ByteString -> Int -> ByteString
hkdf salt input = HKDF.expand (HKDF.extract salt input :: HKDF.PRK SHA256) BS.empty


-- | Handshake nonce (Chromium noise.cc): big-endian counter, then 8 zeros.
handshakeNonce :: Word32 -> ByteString
handshakeNonce counter = bigEndian32 counter <> BS.replicate 8 0


-- | Message nonce (§6.2): 8 zeros, then the big-endian counter.
transportNonce :: Word32 -> ByteString
transportNonce counter = BS.replicate 8 0 <> bigEndian32 counter


bigEndian32 :: Word32 -> ByteString
bigEndian32 value =
    BS.pack [fromIntegral (value `div` (256 ^ shift)) | shift <- [3, 2, 1, 0 :: Int]]


seal :: ByteString -> ByteString -> ByteString -> ByteString -> Either NoiseError ByteString
seal key nonce additional plaintext = do
    aead <- aeadFor key nonce
    let
        (AuthTag tag, ciphertext) = aeadSimpleEncrypt aead additional plaintext 16
    pure (ciphertext <> convert tag)


open
    :: ByteString
    -> ByteString
    -> ByteString
    -> ByteString
    -> Either NoiseError (Maybe ByteString)
open key nonce additional sealed
    | BS.length sealed < 16 = Right Nothing
    | otherwise = do
        aead <- aeadFor key nonce
        let
            (ciphertext, tag) = BS.splitAt (BS.length sealed - 16) sealed
        -- AuthTag's Eq is constant-time.
        pure (aeadSimpleDecrypt aead additional ciphertext (AuthTag (convert tag)))


aeadFor :: ByteString -> ByteString -> Either NoiseError (AEAD AES256)
aeadFor key nonce = case cipherInit key :: CryptoFailable AES256 of
    CryptoFailed _ -> Left CipherInitializationFailed
    CryptoPassed cipher -> case aeadInit AEAD_GCM cipher nonce of
        CryptoFailed _ -> Left CipherInitializationFailed
        CryptoPassed aead -> Right aead
