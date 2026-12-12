{-# LANGUAGE OverloadedStrings #-}

module Hasskey.PXP.BLE.Internal
    ( BLEAdvertisement (..)
    , BLEAdvertisementError (..)
    , KeyPurpose (..)
    , pxpBLEServiceUUID
    , derivePXPKey
    , decryptAdvertisementWithSecret
    )
where

import Crypto.Cipher.AES (AES256)
import Crypto.Cipher.Types (BlockCipher (ecbDecrypt), Cipher (cipherInit))
import Crypto.Error (CryptoError, CryptoFailable (..))
import Crypto.Hash (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Data.Bits (shiftL)
import Data.ByteArray (constEq, convert)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Word (Word16, Word8)

import Crypto.KDF.HKDF qualified as HKDF
import Data.ByteString qualified as BS


{- | Decrypted fields from the first 20 bytes of PXP BLE service data, plus
the bytes after them (PXP 1.0 WD §5.4.1 advertisement suffix, a CBOR map
that only a BLE data channel reads). The 16-byte plaintext is kept whole
because it is the salt of the PSK derivation (§6.2).
-}
data BLEAdvertisement = BLEAdvertisement {
    advertisementPlaintext :: !ByteString
    , connectionNonce :: !ByteString
    , routingId :: !ByteString
    , tunnelServerDomainId :: !Word16
    , advertisementSuffix :: !ByteString
    }
    deriving stock (Eq, Show)


-- | Rejection reasons for a PXP BLE service-data candidate.
data BLEAdvertisementError
    = UnsupportedServiceUUID Text
    | QRSecretLengthInvalid Int
    | AdvertisementTooShort Int
    | AuthenticationTagMismatch
    | AESInitializationFailed CryptoError
    | ReservedFlagsNonzero Word8
    | InvalidDecryptedDomainLength Int
    deriving stock (Eq, Show)


-- | PXP 1.0 WD §5.4.1 key purposes (HKDF info, 32-bit little-endian).
data KeyPurpose
    = EIDKeyPurpose
    | TunnelIDPurpose
    | PSKPurpose
    deriving stock (Eq, Show)


-- | HKDF-SHA256 (RFC 5869) with the purpose as info. Empty salt means none.
derivePXPKey :: KeyPurpose -> ByteString -> ByteString -> Int -> ByteString
derivePXPKey purpose secret salt =
    HKDF.expand (HKDF.extract salt secret :: HKDF.PRK SHA256) info
    where
        info = BS.pack [purposeValue, 0, 0, 0]
        purposeValue = case purpose of
            EIDKeyPurpose -> 1
            TunnelIDPurpose -> 2
            PSKPurpose -> 3


-- | PXP 1.0 WD §5.4.1 service UUID.
pxpBLEServiceUUID :: Text
pxpBLEServiceUUID = "0000fff9-0000-1000-8000-00805f9b34fb"


-- | Derive the EID key and decrypt the first 20 service-data bytes.
decryptAdvertisementWithSecret
    :: ByteString
    -> ByteString
    -> Either BLEAdvertisementError BLEAdvertisement
decryptAdvertisementWithSecret qrSecret serviceData
    | BS.length qrSecret /= 16 = Left (QRSecretLengthInvalid (BS.length qrSecret))
    | BS.length serviceData < 20 = Left (AdvertisementTooShort (BS.length serviceData))
    | otherwise = do
        let
            eidKey = derivePXPKey EIDKeyPurpose qrSecret BS.empty 64
            aesKey = BS.take 32 eidKey
            macKey = BS.drop 32 eidKey
            encryptedPayload = BS.take 16 serviceData
            receivedTag = BS.take 4 (BS.drop 16 serviceData)
            expectedTag =
                BS.take
                    4
                    ( convert
                        (hmacGetDigest (hmac macKey encryptedPayload :: HMAC SHA256))
                    )
        if constEq expectedTag receivedTag
            then decryptPayload aesKey encryptedPayload (BS.drop 20 serviceData)
            else Left AuthenticationTagMismatch


decryptPayload
    :: ByteString
    -> ByteString
    -> ByteString
    -> Either BLEAdvertisementError BLEAdvertisement
decryptPayload aesKey encryptedPayload suffix =
    case cipherInit aesKey :: CryptoFailable AES256 of
        CryptoFailed cryptoError -> Left (AESInitializationFailed cryptoError)
        CryptoPassed cipher ->
            let
                plaintext = ecbDecrypt cipher encryptedPayload :: ByteString
                (flags, restAfterFlags) = BS.splitAt 1 plaintext
                (nonce, restAfterNonce) = BS.splitAt 10 restAfterFlags
                (advertRoutingId, encodedDomain) = BS.splitAt 3 restAfterNonce
            in
                case BS.uncons flags of
                    Just (0, _) -> do
                        domain <- decodeLittleEndian16 encodedDomain
                        Right
                            BLEAdvertisement {
                                advertisementPlaintext = plaintext
                                , connectionNonce = nonce
                                , routingId = advertRoutingId
                                , tunnelServerDomainId = domain
                                , advertisementSuffix = suffix
                                }
                    Just (flag, _) -> Left (ReservedFlagsNonzero flag)
                    Nothing -> Left (AdvertisementTooShort (BS.length plaintext))


decodeLittleEndian16 :: ByteString -> Either BLEAdvertisementError Word16
decodeLittleEndian16 bytes =
    case BS.unpack bytes of
        [low, high] -> Right (fromIntegral low + (fromIntegral high `shiftL` 8))
        _ -> Left (InvalidDecryptedDomainLength (BS.length bytes))
