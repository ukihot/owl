{- | owl と hushway の IPC のメッセージ（設計書 9.9.3・9.9.4、@proto/owl/ipc/v1/ipc.proto@）。

hushway からの値は信頼できない入力として、長さ・型・版・識別子を確かめてから型付きの値にする（NFR-SEC-014）。
符号化は @proto/owl/ipc/v1/vectors.txt@ の例で Rust の実装と一致することを確かめる。
Exporter の値は認証の署名のためだけに持ち、'Show' でも中身を出さない。
-}
module Owl.Infrastructure.Ipc.Message
    ( protocolVersion
    , maxMessage
    , tokenLength
    , proofLimit
    , Address
    , addressIp
    , addressPort
    , mkAddress
    , parseAddress
    , renderAddress
    , Exporter
    , exporterBytes
    , ToEngine (..)
    , FromEngine (..)
    , encodeToEngine
    , decodeFromEngine
    , framed
    , frameLength
    )
where

import Control.Monad (guard)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.Char (digitToInt, isDigit, isHexDigit)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word16, Word32, Word64, Word8)
import Numeric (showHex)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Infrastructure.Ipc.Wire
import Owl.Query.NetworkPulse
    ( ConnNo (..)
    , ConnRole (..)
    , IoFailure (..)
    , ListenFailure (..)
    , RejectKind (..)
    , Telemetry (..)
    )


-- | プロトコルの版。
protocolVersion :: Word32
protocolVersion = 1


-- | メッセージの最大長（バイト）。
maxMessage :: Int
maxMessage = 16 * 1024 * 1024


-- | セッショントークンの長さ（バイト）。
tokenLength :: Int
tokenLength = 32


-- | 証明の長さの上限（バイト）。
proofLimit :: Int
proofLimit = 1024


-- | アドレス（IPv4 は 4 バイト、IPv6 は 16 バイト）。
data Address = Address
    { addressIp :: ByteString
    , addressPort :: Word16
    }
    deriving stock (Eq, Show)


mkAddress :: ByteString -> Word16 -> Maybe Address
mkAddress ip port
    | BS.length ip `elem` [4, 16] = Just (Address ip port)
    | otherwise = Nothing


{- | @a.b.c.d:port@（IPv4）または @[…]:port@（IPv6）を読む。
IPv6 の埋め込みの IPv4・ゾーン（@%eth0@）は読まない（IPC のアドレスにゾーンの欄がない）。
-}
parseAddress :: Text -> Maybe Address
parseAddress t = case T.stripPrefix "[" t of
    Just rest -> do
        let
            (inner, after) = T.breakOn "]:" rest
        port <- T.stripPrefix "]:" after >>= decimal 65535
        groups <- ipv6Groups inner
        mkAddress (BS.pack (concatMap octetsOf groups)) (fromIntegral port)
    Nothing -> case T.splitOn ":" t of
        [host, port] -> do
            octets <- traverse (decimal 255) (T.splitOn "." host)
            guard (length octets == 4)
            p <- decimal 65535 port
            mkAddress (BS.pack (map fromIntegral octets)) (fromIntegral p)
        _ -> Nothing
    where
        -- 先頭の 0 を許さない（同じ値に二つの書き方を許さない）
        decimal :: Int -> Text -> Maybe Int
        decimal limit d = do
            guard (not (T.null d) && T.length d <= 5 && T.all isDigit d)
            guard (d == "0" || T.take 1 d /= "0")
            let
                n = T.foldl' (\acc c -> acc * 10 + fromEnum c - fromEnum '0') 0 d
            n <$ guard (n <= limit)
        octetsOf :: Word16 -> [Word8]
        octetsOf g = [fromIntegral (g `shiftR` 8), fromIntegral g]


-- | 8 つの 16 ビットの組。@::@ は一度だけ、1 つ以上の 0 の組を表す。
ipv6Groups :: Text -> Maybe [Word16]
ipv6Groups text = case T.splitOn "::" text of
    [whole] -> do
        groups <- side whole
        groups <$ guard (length groups == 8)
    [left, right] -> do
        ls <- side left
        rs <- side right
        let
            zeros = 8 - length ls - length rs
        guard (zeros >= 1)
        pure (ls <> replicate zeros 0 <> rs)
    _ -> Nothing
    where
        side part
            | T.null part = Just []
            | otherwise = traverse hex16 (T.splitOn ":" part)
        hex16 g = do
            guard (T.length g >= 1 && T.length g <= 4 && T.all isHexDigit g)
            pure (T.foldl' (\acc c -> acc * 16 + fromIntegral (digitToInt c)) 0 g)


-- | 表示用。IPv6 は @[…]:port@ で、最も長い 0 の連なり（2 組以上、同じ長さなら最初）を @::@ にする（RFC 5952）。
renderAddress :: Address -> Text
renderAddress (Address ip port)
    | BS.length ip == 4 = T.intercalate "." (map (T.pack . show) (BS.unpack ip)) <> suffix
    | otherwise = "[" <> compressed (groupsOf (BS.unpack ip)) <> "]" <> suffix
    where
        suffix = ":" <> T.pack (show port)
        groupsOf (hi : lo : rest) = (fromIntegral hi `shiftL` 8 .|. fromIntegral lo :: Word16) : groupsOf rest
        groupsOf _ = []
        hex g = T.pack (showHex g "")
        joined = T.intercalate ":" . map hex
        compressed groups = case longestZeroRun groups of
            Just (start, len) -> joined (take start groups) <> "::" <> joined (drop (start + len) groups)
            Nothing -> joined groups


-- | 2 組以上の 0 の連なりのうち最も長いもの（同じ長さなら最初）の位置と長さ。
longestZeroRun :: [Word16] -> Maybe (Int, Int)
longestZeroRun groups = foldl longer Nothing runs
    where
        runs =
            [ (i, length (takeWhile (== 0) (drop i groups)))
            | (i, g, previous) <- zip3 [0 ..] groups (1 : groups)
            , g == 0
            , previous /= 0
            ]
        longer best candidate@(_, len)
            | len < 2 = best
            | otherwise = case best of
                Just (_, bestLen) | bestLen >= len -> best
                _ -> Just candidate


-- | TLS Exporter の値（32 バイト）。中身を表示しない。
newtype Exporter = Exporter ByteString
    deriving stock Eq


instance Show Exporter where
    show _ = "Exporter <redacted>"


exporterBytes :: Exporter -> ByteString
exporterBytes (Exporter b) = b


-- | owl → hushway。
data ToEngine
    = Start UUID Address
    | Connect Address
    | AuthProof Word64 ByteString
    | AuthDecline Word64
    | PeerVerdict Word64 Bool
    | Announce Word64 ByteString
    deriving stock (Eq, Show)


-- | hushway → owl。
data FromEngine
    = Hello Word32 ByteString
    | StartFailed ListenFailure
    | AuthChallenge Word64 Exporter ConnRole UUID
    | PeerProof Word64 ByteString
    | PeerAuthenticated Word64 UUID
    | ConnectionClosed Word64
    | ManifestAnnounced Word64 UUID Word64 ByteString
    | EngineTelemetry Telemetry
    deriving stock (Eq, Show)


encodeToEngine :: ToEngine -> ByteString
encodeToEngine =
    run . \case
        Start peer listen -> message 1 (bytes 1 (uuidBytes peer) <> message 2 (address listen))
        Connect to -> message 2 (message 1 (address to))
        AuthProof conn proof -> message 3 (varint 1 conn <> bytes 2 proof)
        AuthDecline conn -> message 4 (varint 1 conn)
        PeerVerdict conn accepted -> message 5 (varint 1 conn <> varint 2 (if accepted then 1 else 0))
        Announce n hash -> message 6 (varint 1 n <> bytes 2 hash)
    where
        address (Address ip port) = bytes 1 ip <> varint 2 (fromIntegral port)


-- | 読めない・定義に合わないメッセージは 'Nothing'。
decodeFromEngine :: ByteString -> Maybe FromEngine
decodeFromEngine input = do
    (n, body) <- decodeFields input >>= lastOf [1 .. 8]
    fields <- case body of
        Bytes b -> decodeFields b
        _ -> Nothing
    let
        u64 i = varintAt i fields
        blob i = bytesAt i fields
        sized len i = blob i >>= \b -> b <$ guard (BS.length b == len)
        peer i = blob i >>= uuidOf
        proof = blob 2 >>= \b -> b <$ guard (BS.length b <= proofLimit)
        hash i = blob i >>= \b -> b <$ guard (BS.length b >= 1 && BS.length b <= 64)
    case n of
        1 -> Hello <$> (u64 1 >>= narrow) <*> sized tokenLength 2
        2 -> StartFailed <$> (u64 1 >>= startFailure)
        3 -> AuthChallenge <$> u64 1 <*> (Exporter <$> sized 32 2) <*> (u64 3 >>= role) <*> peer 4
        4 -> PeerProof <$> u64 1 <*> proof
        5 -> PeerAuthenticated <$> u64 1 <*> peer 2
        6 -> ConnectionClosed <$> u64 1
        7 -> ManifestAnnounced <$> u64 1 <*> peer 2 <*> u64 3 <*> hash 4
        _ -> EngineTelemetry <$> telemetry fields


telemetry :: Fields -> Maybe Telemetry
telemetry fields = do
    kind <- varintAt 1 fields
    case kind of
        1 -> Listening <$> address
        2 -> Dialing <$> conn <*> address
        3 -> Incoming <$> conn <*> address
        4 -> DialFailed <$> address
        5 -> TooManyConnections <$> address
        6 -> Established <$> conn <*> (varintAt 4 fields >>= role)
        7 -> Authenticated <$> conn <*> peer
        8 -> AuthRejected <$> conn <*> (varintAt 6 fields >>= rejectKind)
        9 -> StreamRefused <$> conn <*> varintAt 7 fields
        10 -> Closed <$> conn
        11 -> Announced <$> varintAt 8 fields <*> (varintAt 9 fields >>= narrow)
        12 -> GossipHeard <$> conn <*> peer <*> varintAt 8 fields
        13 -> GossipRefused <$> conn
        14 -> StreamBlocked <$> conn <*> varintAt 7 fields
        15 -> SendFailed <$> (varintAt 10 fields >>= ioFailure)
        16 -> ReceiveFailed <$> (varintAt 10 fields >>= ioFailure)
        _ -> Nothing
    where
        conn = ConnNo <$> varintAt 2 fields
        peer = bytesAt 5 fields >>= uuidOf
        address = do
            body <- messageAt 3 fields >>= id
            inner <- decodeFields body
            ip <- bytesAt 1 inner
            port <- varintAt 2 inner >>= narrow
            renderAddress <$> mkAddress ip port


role :: Word64 -> Maybe ConnRole
role = \case
    1 -> Just Dialer
    2 -> Just Listener
    _ -> Nothing


startFailure :: Word64 -> Maybe ListenFailure
startFailure = \case
    1 -> Just AddressInUse
    2 -> Just AddressNotAvailable
    3 -> Just PermissionDenied
    4 -> Just TlsFailure
    5 -> Just OtherListenFailure
    _ -> Nothing


rejectKind :: Word64 -> Maybe RejectKind
rejectKind = \case
    1 -> Just ProtocolViolation
    2 -> Just LocalOutOfOrder
    3 -> Just LocalRefused
    4 -> Just PeerRefused
    5 -> Just LocalDeclined
    _ -> Nothing


ioFailure :: Word64 -> Maybe IoFailure
ioFailure = \case
    1 -> Just NetworkDown
    2 -> Just NetworkUnreachable
    3 -> Just HostUnreachable
    4 -> Just ConnectionReset
    5 -> Just OtherIoFailure
    _ -> Nothing


-- | 範囲に収まらない値は 'Nothing'（黙って切り詰めない）。
narrow :: forall a. (Bounded a, Integral a) => Word64 -> Maybe a
narrow v = fromIntegral v <$ guard (v <= fromIntegral (maxBound :: a))


uuidBytes :: UUID -> ByteString
uuidBytes = LBS.toStrict . UUID.toByteString


uuidOf :: ByteString -> Maybe UUID
uuidOf = UUID.fromByteString . LBS.fromStrict


run :: Builder -> ByteString
run = LBS.toStrict . B.toLazyByteString


-- | 長さ（4 バイト、ビッグエンディアン）を前置する。最大長を超えれば 'Nothing'。
framed :: ByteString -> Maybe ByteString
framed body
    | BS.length body > maxMessage = Nothing
    | otherwise = Just (run (B.word32BE (fromIntegral (BS.length body)) <> B.byteString body))


-- | 前置された長さを読む。最大長を超えれば 'Nothing'。
frameLength :: ByteString -> Maybe Int
frameLength header = case BS.unpack header of
    [a, b, c, d] ->
        let
            n = foldl (\acc x -> acc `shiftL` 8 .|. fromIntegral x) 0 [a, b, c, d] :: Word64
        in
            fromIntegral n <$ guard (n <= fromIntegral maxMessage)
    _ -> Nothing
