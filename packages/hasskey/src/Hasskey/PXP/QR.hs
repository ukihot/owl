{- | FIDO URI encoding and QR payload creation for PXP.
The QR map follows PXP 1.0 Working Draft §5.3.1.

The FIDO URI is a bearer secret: anyone who scans it can complete the
ceremony as the phone side. 'qrSessionUri' exposes it to the application
(that is how renderers work), so do not log or persist it.
-}
module Hasskey.PXP.QR
    ( QRDecodeError (..)
    , QRChannel (..)
    , QRFlow (..)
    , QRConfig
    , QRSession
    , QRPayloadError (..)
    , encodeFidoUri
    , decodeFidoUri
    , digitEncode
    , digitDecode
    , mkQRConfig
    , generateQRSession
    , qrSessionUri
    , qrSessionAllowsChannel
    , encodeQRPayload
    )
where

import Crypto.PubKey.ECC.Generate (generate)
import Crypto.PubKey.ECC.Types
    ( Curve
    , CurveName (SEC_p256r1)
    , Point (..)
    , getCurveByName
    )
import Crypto.Random (getRandomBytes)
import Data.Bits (shiftL, shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString.Builder
    ( Builder
    , byteString
    , toLazyByteString
    , word16BE
    , word32BE
    , word64BE
    , word8
    )
import Data.Char (ord)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word16, Word32, Word64, Word8)

import Crypto.PubKey.ECC.ECDSA qualified as ECDSA
import Crypto.PubKey.ECC.Prim qualified as ECC
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Hasskey.PXP.QR.Internal
    ( QRChannel (..)
    , QRFlow (..)
    , QRSession (..)
    , QRTransportPolicy (..)
    , qrSessionAllowsChannel
    )


-- | Reasons why a FIDO URI or its digit-encoded payload is malformed.
data QRDecodeError
    = InvalidScheme
    | InvalidDigit
    | InvalidRemainderLength Int
    | BlockValueOutOfRange
    | RemainderValueOutOfRange
    deriving stock (Eq, Show)


{- | Validated channel configuration for a QR-initiated PXP transaction.
The domain count is the number of assigned tunnel domains known to this
implementation, not a count supplied by the remote peer.
-}
data QRConfig = QRConfig {
    qrFlow :: !QRFlow
    , qrChannels :: !(NonEmpty QRChannel)
    }


-- | Errors in QR configuration or payload inputs.
data QRPayloadError
    = DuplicateQRChannel
    | QRChannelNotImplemented QRChannel
    | InvalidPublicKey
    | InvalidQRSecretLength Int
    deriving stock (Eq, Show)


-- | Add the PXP FIDO URI scheme to digit-encoded payload bytes.
encodeFidoUri :: ByteString -> Text
encodeFidoUri = ("FIDO:/" <>) . digitEncode


-- | Decode the PXP FIDO URI scheme and digit encoding into payload bytes.
decodeFidoUri :: Text -> Either QRDecodeError ByteString
decodeFidoUri uri = case T.stripPrefix "FIDO:/" uri of
    Nothing -> Left InvalidScheme
    Just digits -> digitDecode digits


-- | Convert bytes into fixed-width decimal groups using the PXP digit encoding.
digitEncode :: ByteString -> Text
digitEncode bytes
    | BS.null bytes = ""
    | BS.length bytes < 7 = encodeRemainder bytes
    | otherwise =
        let
            (block, rest) = BS.splitAt 7 bytes
        in
            encodeFixed 17 (littleEndianValue block) <> digitEncode rest


-- | Decode fixed-width decimal groups, rejecting invalid widths and overflow.
digitDecode :: Text -> Either QRDecodeError ByteString
digitDecode digits = do
    let
        digitCount = T.length digits
        blockCount = digitCount `div` 17
        blockDigitsCount = blockCount * 17
        (blocks, remainder) = T.splitAt blockDigitsCount digits
    decodedBlocks <- decodeBlocks blocks
    decodedRemainder <- decodeRemainder remainder
    pure (BS.concat (decodedBlocks <> [decodedRemainder]))


encodeRemainder :: ByteString -> Text
encodeRemainder bytes = encodeFixed digitWidth (littleEndianValue bytes)
    where
        digitWidth = case BS.length bytes of
            0 -> 0
            1 -> 3
            2 -> 5
            3 -> 8
            4 -> 10
            5 -> 13
            _ -> 15


encodeFixed :: Int -> Integer -> Text
encodeFixed width value =
    let
        digits = T.pack (show value)
        padding = width - T.length digits
    in
        T.replicate padding "0" <> digits


decodeBlocks :: Text -> Either QRDecodeError [ByteString]
decodeBlocks digits
    | T.null digits = Right []
    | otherwise = do
        let
            (block, rest) = T.splitAt 17 digits
        value <- parseDecimal block
        bytes <- decodeFixedWidth 7 value BlockValueOutOfRange
        (bytes :) <$> decodeBlocks rest


decodeRemainder :: Text -> Either QRDecodeError ByteString
decodeRemainder digits
    | T.null digits = Right BS.empty
    | otherwise = case remainderWidth (T.length digits) of
        Nothing -> Left (InvalidRemainderLength (T.length digits))
        Just byteWidth -> do
            value <- parseDecimal digits
            decodeFixedWidth byteWidth value RemainderValueOutOfRange


remainderWidth :: Int -> Maybe Int
remainderWidth digitWidth = case digitWidth of
    3 -> Just 1
    5 -> Just 2
    8 -> Just 3
    10 -> Just 4
    13 -> Just 5
    15 -> Just 6
    _ -> Nothing


decodeFixedWidth
    :: Int
    -> Integer
    -> QRDecodeError
    -> Either QRDecodeError ByteString
decodeFixedWidth byteWidth value outOfRange
    | value > maxValue = Left outOfRange
    | otherwise =
        Right
            ( BS.pack
                [ fromIntegral ((value `shiftR` (index * 8)) .&. 0xff)
                | index <- [0 .. byteWidth - 1]
                ]
            )
    where
        maxValue = (1 `shiftL` (byteWidth * 8)) - 1


littleEndianValue :: ByteString -> Integer
littleEndianValue =
    BS.foldr
        (\byte value -> (value `shiftL` 8) + fromIntegral byte)
        0


parseDecimal :: Text -> Either QRDecodeError Integer
parseDecimal digits
    | T.any (not . isDecimalDigit) digits = Left InvalidDigit
    | otherwise =
        Right
            ( T.foldl'
                (\value digit -> value * 10 + toInteger (ord digit - ord '0'))
                0
                digits
            )


isDecimalDigit :: Char -> Bool
isDecimalDigit character = character >= '0' && character <= '9'


-- | Validate an explicitly selected flow and an implemented transport.
mkQRConfig
    :: QRFlow
    -> NonEmpty QRChannel
    -> Either QRPayloadError QRConfig
mkQRConfig flow channels = do
    validateChannels channels
    pure
        QRConfig {
            qrFlow = flow
            , qrChannels = channels
            }


{- | Generate an ephemeral P-256 key pair, 16-byte QR secret and FIDO URI.
PXP uses this key pair for ECDH; it is not an ECDSA signing key.
-}
generateQRSession :: QRConfig -> IO (Either QRPayloadError QRSession)
generateQRSession QRConfig {qrFlow, qrChannels} = do
    secret <- getRandomBytes 16
    (publicKey, privateKey) <- generate p256Curve
    epochSeconds <- floor <$> getPOSIXTime
    let
        timestamp = fromInteger epochSeconds :: Word64
        publicPoint = ECDSA.public_q publicKey
    case encodeQRPayload
        publicPoint
        secret
        timestamp
        qrFlow
        qrChannels of
        Left payloadError -> pure (Left payloadError)
        Right payload ->
            pure
                ( Right
                    QRSession {
                        qrSessionUri = encodeFidoUri payload
                        , qrSessionSecret = secret
                        , qrSessionPrivateKey = privateKey
                        , qrSessionFlow = qrFlow
                        , qrSessionChannels = qrChannels
                        , qrSessionTransportPolicy =
                            if qrChannels == BLEChannel :| []
                                then LocalOnly
                                else NetworkAllowed
                        }
                )


{- | Encode a PXP QR map as canonical CBOR. The point and channel list are
validated, and map keys are emitted in ascending order using definite sizes.
-}
encodeQRPayload
    :: Point
    -> ByteString
    -> Word64
    -> QRFlow
    -> NonEmpty QRChannel
    -> Either QRPayloadError ByteString
encodeQRPayload publicPoint secret timestamp flow channels = do
    validateChannels channels
    if BS.length secret == 16
        then pure ()
        else Left (InvalidQRSecretLength (BS.length secret))
    compressedPublicKey <- compressP256Point publicPoint
    pure
        ( BL.toStrict
            ( toLazyByteString
                ( cborArgument 5 6
                    <> cborArgument 0 0
                    <> cborByteString compressedPublicKey
                    <> cborArgument 0 1
                    <> cborByteString secret
                    <> cborArgument 0 2
                    <> cborArgument 0 0
                    <> cborArgument 0 3
                    <> cborArgument 0 timestamp
                    <> cborArgument 0 5
                    <> cborTextString (flowValue flow)
                    <> cborArgument 0 6
                    <> cborArgument 4 (fromIntegral (NE.length channels))
                    <> foldMap (cborArgument 0 . channelValue) channels
                )
            )
        )


validateChannels
    :: NonEmpty QRChannel
    -> Either QRPayloadError ()
validateChannels channels
    | hasDuplicateChannels channels = Left DuplicateQRChannel
    | Just unavailable <- firstUnavailableChannel (NE.toList channels) =
        Left (QRChannelNotImplemented unavailable)
    | otherwise = Right ()


firstUnavailableChannel :: [QRChannel] -> Maybe QRChannel
firstUnavailableChannel [] = Nothing
firstUnavailableChannel (channel : channels)
    | isChannelImplemented channel = firstUnavailableChannel channels
    | otherwise = Just channel


{- | A channel may be declared only when its data transport exists. BLE
proximity (the advertisement) is separate and needed for every channel; the
BLE data channel (L2CAP CoC, §6.1.2) is not implemented yet.
-}
isChannelImplemented :: QRChannel -> Bool
isChannelImplemented WebSocketChannel = True
isChannelImplemented BLEChannel = False


hasDuplicateChannels :: NonEmpty QRChannel -> Bool
hasDuplicateChannels (_ :| []) = False
hasDuplicateChannels (first :| [second]) = first == second
hasDuplicateChannels (_ :| _) = True


compressP256Point :: Point -> Either QRPayloadError ByteString
compressP256Point PointO = Left InvalidPublicKey
compressP256Point point@(Point x y)
    | not (ECC.isPointValid p256Curve point) = Left InvalidPublicKey
    | otherwise =
        Right
            ( BS.cons
                (if odd y then 0x03 else 0x02)
                ( BS.pack
                    [ fromInteger ((x `shiftR` (index * 8)) .&. 0xff)
                    | index <- reverse [0 .. 31]
                    ]
                )
            )


p256Curve :: Curve
p256Curve = getCurveByName SEC_p256r1


channelValue :: QRChannel -> Word64
channelValue WebSocketChannel = 0
channelValue BLEChannel = 1


cborByteString :: ByteString -> Builder
cborByteString bytes =
    cborArgument 2 (fromIntegral (BS.length bytes)) <> byteString bytes


cborTextString :: Text -> Builder
cborTextString value =
    let
        utf8 = TE.encodeUtf8 value
    in
        cborArgument 3 (fromIntegral (BS.length utf8)) <> byteString utf8


flowValue :: QRFlow -> Text
flowValue MakeCredential = "mc"
flowValue GetAssertion = "ga"


cborArgument :: Word8 -> Word64 -> Builder
cborArgument majorType value
    | value < 24 =
        word8 (majorType * 32 + fromIntegral value)
    | value <= fromIntegral (maxBound :: Word8) =
        word8 (majorType * 32 + 24) <> word8 (fromIntegral value)
    | value <= fromIntegral (maxBound :: Word16) =
        word8 (majorType * 32 + 25) <> word16BE (fromIntegral value)
    | value <= fromIntegral (maxBound :: Word32) =
        word8 (majorType * 32 + 26) <> word32BE (fromIntegral value)
    | otherwise =
        word8 (majorType * 32 + 27) <> word64BE value
