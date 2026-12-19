{- | owl と hushway の IPC のメッセージ（設計書 9.9.3・9.9.4、@proto/owl/ipc/v1/ipc.proto@）。

hushway からの値は信頼できない入力として、長さ・型・版・識別子を確かめてから型付きの値にする（NFR-SEC-014）。
符号化は @proto/owl/ipc/v1/vectors.txt@ の例で Rust の実装と一致することを確かめる。
Exporter の値は認証の署名のためだけに持ち、'Show' でも中身を出さない。
-}
module Infrastructure.Ipc.Message
    ( protocolVersion
    , maxMessage
    , tokenLength
    , proofLimit
    , pairPayloadLimit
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
    , ScanCandidate (..)
    , ScanFailure (..)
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
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Infrastructure.Ipc.Wire
import Query.NetworkPulse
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


-- | ペアリングの受け渡しの長さの上限（バイト。9.10.3）。
pairPayloadLimit :: Int
pairPayloadLimit = 256 * 1024


-- | アドレス（IPv4 は 4 バイト、IPv6 は 16 バイト）。
data Address = Address {
    addressIp :: ByteString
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
    | BS.length ip == 4 = T.intercalate "." (map (T.show) (BS.unpack ip)) <> suffix
    | otherwise = "[" <> compressed (groupsOf (BS.unpack ip)) <> "]" <> suffix
    where
        suffix = ":" <> T.show port
        groupsOf (hi : lo : rest) = (fromIntegral hi `shiftL` 8 .|. fromIntegral lo :: Word16) : groupsOf rest
        groupsOf _ = []
        hex g = T.pack (showHex g "")
        joined = T.intercalate ":" . map hex
        compressed groups = case longestZeroRun groups of
            Just (start, len) -> joined (take start groups) <> "::" <> joined (drop (start + len) groups)
            Nothing -> joined groups


-- | 2 組以上の 0 の連なりのうち最も長いもの（同じ長さなら最初）の位置と長さ。
longestZeroRun :: [Word16] -> Maybe (Int, Int)
longestZeroRun groups = foldl' longer Nothing runs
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
    = -- | 自端末・待ち受けるアドレス・mDNS の不透明な組織の値（32 バイト、なければ空）
      Start UUID Address ByteString
    | Connect Address
    | AuthProof Word64 ByteString
    | AuthDecline Word64
    | PeerVerdict Word64 Bool
    | Announce Word64 ByteString
    | PairPayload Word64 ByteString
    | -- | Anti-Entropy の在庫（要求番号・16 バイトずつ並べたオブジェクト ID）
      Inventory Word64 ByteString
    | -- | 転送する暗号化オブジェクト（要求番号・オブジェクト ID・バイト列・優先クラスか）
      ObjectData Word64 UUID ByteString Bool
    | ObjectMissing Word64 UUID
    | -- | 自端末の Manifest（要求番号・seq・バイト列）
      ManifestData Word64 Word64 ByteString
    | -- | 原本の区切り（要求番号・位置・全体・包装した転送鍵・nonce・暗号文・区切りのハッシュ）
      EvidenceData Word64 Word64 Word64 ByteString ByteString ByteString ByteString
    | EvidenceRefused Word64 Word64
    | -- | 原本の取得（相手の端末・証憑 ID・再開位置）
      FetchEvidence UUID UUID Word64
    | -- | 今すぐ照合する（接続番号、0 はすべて）
      SyncNow Word64
    | -- | Discovery Lease の告知（owl が署名した不透明なバイト列、1〜1024 バイト。6.21.5）
      LeaseAnnounce ByteString
    | -- | 保存先のファイル探索（要求番号・根・件数上限・深さ上限・全体ハッシュの大きさ上限・全体ハッシュを読むか。6.21.5）
      ScanStorage Word64 Text Word64 Word64 Word64 Bool
    deriving stock (Eq, Show)


-- | 探索で見つけた候補。場所は根からの相対パスで、識別子ではない。
data ScanCandidate = ScanCandidate {
    scanLocator :: Text
    , scanSize :: Word64
    , scanPartialHash :: ByteString
    -- ^ 部分ハッシュ（32 バイト。同一性の確定には使わない）
    , scanFullHash :: Maybe ByteString
    -- ^ 全体の SHA-256（読んでいなければ 'Nothing'）
    }
    deriving stock (Eq, Show)


-- | 探索そのものの失敗。空の結果とは区別する。
data ScanFailure
    = ScanRootMissing
    | ScanRootNotDirectory
    | ScanRootUnreadable
    | ScanInvalidLimits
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
    | PairReceived Word64 ByteString
    | InventoryRequest Word64
    | ObjectRequest Word64 UUID
    | ManifestRequest Word64
    | -- | 受け取った暗号化オブジェクト（接続・送った端末・オブジェクト ID・ObjectHash・バイト列）
      ReceivedObject Word64 UUID UUID ByteString ByteString
    | ReceivedManifest Word64 UUID ByteString
    | -- | 原本の要求（要求番号・接続・要求した端末・証憑 ID・位置）
      EvidenceRequest Word64 Word64 UUID UUID Word64
    | -- | 原本の区切り（接続・送った端末・証憑 ID・位置・全体・包装した転送鍵・nonce・暗号文・ハッシュ）
      EvidenceChunk Word64 UUID UUID Word64 Word64 ByteString ByteString ByteString ByteString
    | EvidenceFailed UUID UUID Word64
    | -- | Discovery Lease の告知が届いた（接続・送った端末・不透明な告知。検証は owl）
      LeaseAnnounced Word64 UUID ByteString
    | -- | 探索の結果（要求番号・候補・飛ばした数・打ち切り・失敗・最後か）
      ScanResult Word64 [ScanCandidate] Word64 Bool (Maybe ScanFailure) Bool
    deriving stock (Eq, Show)


encodeToEngine :: ToEngine -> ByteString
encodeToEngine =
    run . \case
        Start peer listen discovery ->
            message
                1
                ( bytes 1 (uuidBytes peer)
                    <> message 2 (address listen)
                    <> if BS.null discovery then mempty else bytes 3 discovery
                )
        Connect to -> message 2 (message 1 (address to))
        AuthProof conn proof -> message 3 (varint 1 conn <> bytes 2 proof)
        AuthDecline conn -> message 4 (varint 1 conn)
        PeerVerdict conn accepted -> message 5 (varint 1 conn <> varint 2 (if accepted then 1 else 0))
        Announce n hash -> message 6 (varint 1 n <> bytes 2 hash)
        PairPayload conn payload -> message 7 (varint 1 conn <> bytes 2 payload)
        Inventory request ids -> message 8 (varint 1 request <> bytes 2 ids)
        ObjectData request objectId body priority ->
            message
                9
                ( varint 1 request
                    <> bytes 2 (uuidBytes objectId)
                    <> bytes 3 body
                    <> varint 4 (if priority then 1 else 0)
                )
        ObjectMissing request objectId ->
            message 10 (varint 1 request <> bytes 2 (uuidBytes objectId))
        ManifestData request manifestSeq body ->
            message 11 (varint 1 request <> varint 2 manifestSeq <> bytes 3 body)
        EvidenceData request offset total wrapped nonce ciphertext hash ->
            message
                12
                ( varint 1 request
                    <> varint 2 offset
                    <> varint 3 total
                    <> bytes 4 wrapped
                    <> bytes 5 nonce
                    <> bytes 6 ciphertext
                    <> bytes 7 hash
                )
        EvidenceRefused request reason -> message 13 (varint 1 request <> varint 2 reason)
        FetchEvidence peer evidence offset ->
            message 14 (bytes 1 (uuidBytes peer) <> bytes 2 (uuidBytes evidence) <> varint 3 offset)
        SyncNow conn -> message 15 (varint 1 conn)
        LeaseAnnounce announcement -> message 16 (bytes 1 announcement)
        ScanStorage request root entries depth fileBytes full ->
            message
                17
                ( varint 1 request
                    <> bytes 2 (TE.encodeUtf8 root)
                    <> varint 3 entries
                    <> varint 4 depth
                    <> varint 5 fileBytes
                    <> varint 6 (if full then 1 else 0)
                )
    where
        address (Address ip port) = bytes 1 ip <> varint 2 (fromIntegral port)


-- | 読めない・定義に合わないメッセージは 'Nothing'。
decodeFromEngine :: ByteString -> Maybe FromEngine
decodeFromEngine input = do
    (n, body) <- decodeFields input >>= lastOf [1 .. 19]
    fields <- case body of
        Bytes b -> decodeFields b
        _ -> Nothing
    let
        u64 i = varintAt i fields
        blob i = bytesAt i fields
        sized len i = blob i >>= \b -> b <$ guard (BS.length b == len)
        peer i = blob i >>= uuidOf
        proof = blob 2 >>= \b -> b <$ guard (BS.length b <= proofLimit)
        pair = blob 2 >>= \b -> b <$ guard (BS.length b <= pairPayloadLimit)
        hash i = blob i >>= \b -> b <$ guard (BS.length b >= 1 && BS.length b <= 64)
        lease i = blob i >>= \b -> b <$ guard (BS.length b >= 1 && BS.length b <= 1024)
    case n of
        1 -> Hello <$> (u64 1 >>= narrow) <*> sized tokenLength 2
        2 -> StartFailed <$> (u64 1 >>= startFailure)
        3 -> AuthChallenge <$> u64 1 <*> (Exporter <$> sized 32 2) <*> (u64 3 >>= role) <*> peer 4
        4 -> PeerProof <$> u64 1 <*> proof
        5 -> PeerAuthenticated <$> u64 1 <*> peer 2
        6 -> ConnectionClosed <$> u64 1
        7 -> ManifestAnnounced <$> u64 1 <*> peer 2 <*> u64 3 <*> hash 4
        8 -> EngineTelemetry <$> telemetry fields
        9 -> PairReceived <$> u64 1 <*> pair
        10 -> InventoryRequest <$> u64 1
        11 -> ObjectRequest <$> u64 1 <*> peer 2
        12 -> ManifestRequest <$> u64 1
        13 -> ReceivedObject <$> u64 1 <*> peer 2 <*> peer 3 <*> hash 4 <*> blob 5
        14 -> ReceivedManifest <$> u64 1 <*> peer 2 <*> blob 3
        15 -> EvidenceRequest <$> u64 1 <*> u64 2 <*> peer 3 <*> peer 4 <*> u64 5
        16 ->
            EvidenceChunk
                <$> u64 1
                <*> peer 2
                <*> peer 3
                <*> u64 4
                <*> u64 5
                <*> blob 6
                <*> blob 7
                <*> blob 8
                <*> hash 9
        17 -> EvidenceFailed <$> peer 1 <*> peer 2 <*> u64 3
        18 -> LeaseAnnounced <$> u64 1 <*> peer 2 <*> lease 3
        19 ->
            ScanResult
                <$> u64 1
                <*> scanCandidates fields
                <*> u64 3
                <*> boolean fields 4
                <*> (u64 5 >>= scanFailure)
                <*> boolean fields 6
        _ -> Nothing
    where
        boolean fs i =
            varintAt i fs >>= \case
                0 -> Just False
                1 -> Just True
                _ -> Nothing
        scanFailure = \case
            0 -> Just Nothing
            1 -> Just (Just ScanRootMissing)
            2 -> Just (Just ScanRootNotDirectory)
            3 -> Just (Just ScanRootUnreadable)
            4 -> Just (Just ScanInvalidLimits)
            _ -> Nothing
        scanCandidates fs = do
            let
                bodies = [b | (2, Bytes b) <- fs]
            guard (length bodies <= 4096)
            guard (all (\(n', v) -> n' /= 2 || isBytes v) fs)
            traverse scanCandidate bodies
        isBytes (Bytes _) = True
        isBytes _ = False
        scanCandidate body = do
            inner <- decodeFields body
            locatorBytes <- bytesAt 1 inner
            locator <- either (const Nothing) Just (TE.decodeUtf8' locatorBytes)
            guard (validLocator locator)
            size <- varintAt 2 inner
            partial <- bytesAt 3 inner >>= \b -> b <$ guard (BS.length b == 32)
            full <-
                bytesAt 4 inner >>= \b -> case BS.length b of
                    0 -> Just Nothing
                    32 -> Just (Just b)
                    _ -> Nothing
            pure (ScanCandidate locator size partial full)
        -- hushway からの場所も信頼しない：絶対パス・親への参照・区切りの混入を拒否する。
        validLocator locator =
            not (T.null locator)
                && T.length locator <= 4096
                && not (T.isPrefixOf "/" locator)
                && not (T.isInfixOf "\\" locator)
                && not (T.isInfixOf "\0" locator)
                && all (\part -> part /= ".." && part /= "." && not (T.null part)) (T.splitOn "/" locator)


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
            n = foldl' (\acc x -> acc `shiftL` 8 .|. fromIntegral x) 0 [a, b, c, d] :: Word64
        in
            fromIntegral n <$ guard (n <= fromIntegral maxMessage)
    _ -> Nothing
