-- | IPC のメッセージ（設計書 9.9.3・9.9.4, NFR-SEC-014）：Rust の実装と同じ符号化の例で確かめる。
module Infrastructure.Ipc.MessageSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder, toLazyByteString)
import Data.Char (digitToInt, isHexDigit)
import Data.UUID.Types (UUID)
import Data.Word (Word16)
import Test.Hspec
import Test.QuickCheck (Gen, choose, cover, elements, forAll, frequency, vectorOf, (===))

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Infrastructure.Ipc.Message
import Infrastructure.Ipc.Wire (bytes, message, varint)
import Query.NetworkPulse


-- | 向き・名前ごとの例（@proto/owl/ipc/v1/vectors.txt@）。
loadVectors :: IO (Map.Map (String, String) ByteString)
loadVectors = do
    contents <- T.unpack . TE.decodeUtf8 <$> BS.readFile "proto/owl/ipc/v1/vectors.txt"
    pure $
        Map.fromList
            [ ((direction, name), unhex hex)
            | [direction, name, hex] <- map words (lines contents)
            , take 1 direction /= "#"
            ]
    where
        unhex = BS.pack . pairs . filter isHexDigit
        pairs (a : b : rest) = fromIntegral (digitToInt a * 16 + digitToInt b) : pairs rest
        pairs _ = []


vector :: Map.Map (String, String) ByteString -> String -> String -> Maybe ByteString
vector vs direction name = Map.lookup (direction, name) vs


uuidOf :: [Int] -> Maybe UUID
uuidOf = UUID.fromByteString . LBS.pack . map fromIntegral


filled :: Int -> Maybe UUID
filled byte = uuidOf (replicate 16 byte)


ipv4 :: [Int] -> Int -> Maybe Address
ipv4 ip port = mkAddress (BS.pack (map fromIntegral ip)) (fromIntegral port)


run :: Builder -> ByteString
run = LBS.toStrict . toLazyByteString


-- | FromEngine の一つの中身（番号・中身）。
fromEngine :: Int -> Builder -> ByteString
fromEngine n body = run (message n body)


-- | テレメトリ（FromEngine の 8 番）。
telemetry :: Builder -> ByteString
telemetry = fromEngine 8


-- | IPv6 の 16 ビットの組。0 を多めにして、0 の連なりの書き方も確かめる。
group :: Gen Word16
group = frequency [(3, pure 0), (1, elements [1, 0xffff, 0xdb8]), (1, choose (0, maxBound))]


-- | どれも読まない（どの例で失敗したかを名前で示す）。
refuses :: [(String, ByteString)] -> Expectation
refuses = mapM_ (\(label, input) -> (label, decodeFromEngine input) `shouldBe` (label, Nothing))


spec :: Spec
spec = do
    describe "the shared vectors" $ do
        it "covers every vector in the file" $ do
            vs <- loadVectors
            Map.size vs `shouldBe` 44
        it "encodes every owl-to-engine message exactly as Rust reads it" $ do
            vs <- loadVectors
            let
                v6 = mkAddress (BS.pack ([0xfe, 0x80] <> replicate 13 0 <> [1])) 4433
                expected =
                    [ ("start", (\p a -> Start p a BS.empty) <$> uuidOf [1 .. 16] <*> ipv4 [0, 0, 0, 0] 4433)
                    ,
                        ( "start-discovery"
                        , (\p a -> Start p a (BS.replicate 32 0xd0)) <$> uuidOf [1 .. 16] <*> ipv4 [0, 0, 0, 0] 4433
                        )
                    , ("connect", Connect <$> v6)
                    , ("auth-proof", Just (AuthProof 7 (BS.pack [1, 2, 3])))
                    , ("auth-decline", Just (AuthDecline 7))
                    , ("peer-verdict-accepted", Just (PeerVerdict 7 True))
                    , ("peer-verdict-refused", Just (PeerVerdict 7 False))
                    , ("announce", Just (Announce 300 (BS.replicate 4 0xab)))
                    , ("pair-payload", Just (PairPayload 7 (BS.pack [1, 2, 3])))
                    , ("inventory", Just (Inventory 9 (BS.replicate 16 0xa1 <> BS.replicate 16 0xb0)))
                    , ("object-data", (\i -> ObjectData 9 i (BS.pack [1, 2, 3]) True) <$> filled 0xa1)
                    , ("object-missing", ObjectMissing 9 <$> filled 0xa1)
                    , ("manifest-data", Just (ManifestData 9 4 (BS.pack [5, 6])))
                    ,
                        ( "evidence-data"
                        , Just (EvidenceData 9 10 100 (BS.pack [1]) (BS.pack [2]) (BS.pack [3, 4]) (BS.replicate 32 0x11))
                        )
                    , ("evidence-refused", Just (EvidenceRefused 9 3))
                    , ("fetch-evidence", FetchEvidence <$> filled 0xb0 <*> filled 0xc0 <*> Just 10)
                    , ("sync-now", Just (SyncNow 3))
                    , ("lease-announce", Just (LeaseAnnounce (BS.pack [1, 2, 3])))
                    , ("scan-storage", Just (ScanStorage 9 "/mnt/nas" 100 4 1024 True))
                    ]
            length expected `shouldBe` 19
            mapM_
                (\(name, msg) -> (name, encodeToEngine <$> msg) `shouldBe` (name, vector vs "owl-to-engine" name))
                expected
        it "reads every engine-to-owl message exactly as Rust writes it" $ do
            vs <- loadVectors
            let
                expected =
                    [ ("hello", Just (Hello 1 (BS.pack [0 .. 31])))
                    , ("start-failed", Just (StartFailed AddressInUse))
                    , ("peer-proof", Just (PeerProof 7 (BS.pack [4, 5])))
                    , ("authenticated", PeerAuthenticated 3 <$> filled 0xb0)
                    , ("closed", Just (ConnectionClosed 3))
                    , ("manifest-announced", (\o -> ManifestAnnounced 3 o 4 (BS.replicate 4 7)) <$> filled 0xa1)
                    , ("telemetry-listening", Just (EngineTelemetry (Listening "192.168.1.12:4433")))
                    , ("telemetry-established", Just (EngineTelemetry (Established (ConnNo 1) Listener)))
                    , ("telemetry-auth-rejected", Just (EngineTelemetry (AuthRejected (ConnNo 3) LocalDeclined)))
                    , ("telemetry-gossip-heard", (\o -> EngineTelemetry (GossipHeard (ConnNo 2) o 5)) <$> filled 0xa1)
                    , ("telemetry-send-failed", Just (EngineTelemetry (SendFailed NetworkUnreachable)))
                    , ("telemetry-announced", Just (EngineTelemetry (Announced 4 2)))
                    , ("pair-payload", Just (PairReceived 7 (BS.pack [1, 2, 3])))
                    , ("inventory-request", Just (InventoryRequest 9))
                    , ("object-request", ObjectRequest 9 <$> filled 0xa1)
                    , ("manifest-request", Just (ManifestRequest 9))
                    ,
                        ( "received-object"
                        , ReceivedObject 3
                            <$> filled 0xb0
                            <*> filled 0xa1
                            <*> Just (BS.replicate 32 0x11)
                            <*> Just (BS.pack [1, 2, 3])
                        )
                    , ("received-manifest", (\f -> ReceivedManifest 3 f (BS.pack [5, 6])) <$> filled 0xb0)
                    , ("evidence-request", EvidenceRequest 9 3 <$> filled 0xb0 <*> filled 0xc0 <*> Just 10)
                    ,
                        ( "evidence-chunk"
                        , EvidenceChunk 3
                            <$> filled 0xb0
                            <*> filled 0xc0
                            <*> Just 10
                            <*> Just 100
                            <*> Just (BS.pack [1])
                            <*> Just (BS.pack [2])
                            <*> Just (BS.pack [3, 4])
                            <*> Just (BS.replicate 32 0x11)
                        )
                    , ("evidence-failed", EvidenceFailed <$> filled 0xb0 <*> filled 0xc0 <*> Just 3)
                    , ("lease-announced", (\f -> LeaseAnnounced 3 f (BS.pack [1, 2, 3])) <$> filled 0xa1)
                    ,
                        ( "scan-result"
                        , Just
                            ( ScanResult
                                9
                                [ScanCandidate "a.bin" 5 (BS.replicate 32 0x11) (Just (BS.replicate 32 0x22))]
                                2
                                True
                                Nothing
                                True
                            )
                        )
                    , ("scan-failed", Just (ScanResult 9 [] 0 False (Just ScanRootMissing) True))
                    ]
            length expected `shouldBe` 24
            mapM_
                (\(name, msg) -> (name, vector vs "engine-to-owl" name >>= decodeFromEngine) `shouldBe` (name, msg))
                expected
        it "reads the auth challenge, keeping the exporter only for signing" $ do
            vs <- loadVectors
            case vector vs "engine-to-owl" "auth-challenge" >>= decodeFromEngine of
                Just (AuthChallenge conn exporter role claimed) -> do
                    (conn, exporterBytes exporter, role, Just claimed)
                        `shouldBe` (7, BS.replicate 32 0xee, Listener, filled 0xa1)
                    show exporter `shouldBe` "Exporter <redacted>"
                other -> expectationFailure ("an auth challenge, got " <> show other)
    describe "decodeFromEngine" $ do
        it "NFR-SEC-014 refuses identifiers, exporters, proofs and hashes of the wrong length" $
            refuses
                [ ("hello token 31", fromEngine 1 (varint 1 1 <> bytes 2 (BS.replicate 31 0)))
                ,
                    ( "exporter 31"
                    , fromEngine
                        3
                        (varint 1 7 <> bytes 2 (BS.replicate 31 0) <> varint 3 2 <> bytes 4 (BS.replicate 16 1))
                    )
                ,
                    ( "claimed 15"
                    , fromEngine
                        3
                        (varint 1 7 <> bytes 2 (BS.replicate 32 0) <> varint 3 2 <> bytes 4 (BS.replicate 15 1))
                    )
                , ("proof 1025", fromEngine 4 (varint 1 7 <> bytes 2 (BS.replicate 1025 0)))
                , ("pair 262145", fromEngine 9 (varint 1 7 <> bytes 2 (BS.replicate 262145 0)))
                , ("peer 17", fromEngine 5 (varint 1 3 <> bytes 2 (BS.replicate 17 0)))
                , ("hash empty", fromEngine 7 (varint 1 3 <> bytes 2 (BS.replicate 16 1) <> varint 3 4))
                ,
                    ( "hash 65"
                    , fromEngine
                        7
                        (varint 1 3 <> bytes 2 (BS.replicate 16 1) <> varint 3 4 <> bytes 4 (BS.replicate 65 1))
                    )
                ]
        it "NFR-SEC-014 refuses unknown or unspecified enumerations instead of guessing" $
            refuses
                [ ("role 0", fromEngine 3 (varint 1 7 <> bytes 2 (BS.replicate 32 0) <> bytes 4 (BS.replicate 16 1)))
                ,
                    ( "role 9"
                    , fromEngine
                        3
                        (varint 1 7 <> bytes 2 (BS.replicate 32 0) <> varint 3 9 <> bytes 4 (BS.replicate 16 1))
                    )
                , ("start failure 0", fromEngine 2 mempty)
                , ("start failure 99", fromEngine 2 (varint 1 99))
                , ("telemetry kind 0", telemetry mempty)
                , ("telemetry kind 99", telemetry (varint 1 99))
                , ("reject reason 0", telemetry (varint 1 8 <> varint 2 3))
                , ("io failure 0", telemetry (varint 1 15))
                ]
        it "NFR-SEC-014 refuses telemetry without the fields its kind needs, or with a broken address" $
            refuses
                [ ("listening without address", telemetry (varint 1 1))
                , ("ip of 5 bytes", telemetry (varint 1 1 <> message 3 (bytes 1 (BS.replicate 5 1) <> varint 2 1)))
                , ("port 65536", telemetry (varint 1 1 <> message 3 (bytes 1 (BS.replicate 4 1) <> varint 2 65536)))
                , ("authenticated without peer", telemetry (varint 1 7 <> varint 2 1))
                , ("gossip heard with a short peer", telemetry (varint 1 12 <> bytes 5 (BS.replicate 3 1)))
                ]
        it "NFR-SEC-014 refuses an empty or unreadable message" $ do
            decodeFromEngine BS.empty `shouldBe` Nothing
            decodeFromEngine (BS.pack [0xff, 0xff]) `shouldBe` Nothing
            decodeFromEngine (fromEngine 99 mempty) `shouldBe` Nothing
        it "reads an IPv6 address and every port, including the boundaries" $ do
            let
                listening ip port = decodeFromEngine (telemetry (varint 1 1 <> message 3 (bytes 1 (BS.pack ip) <> varint 2 port)))
            listening ([0xfe, 0x80] <> replicate 13 0 <> [1]) 4433
                `shouldBe` Just (EngineTelemetry (Listening "[fe80::1]:4433"))
            listening [127, 0, 0, 1] 0 `shouldBe` Just (EngineTelemetry (Listening "127.0.0.1:0"))
            listening [127, 0, 0, 1] 65535 `shouldBe` Just (EngineTelemetry (Listening "127.0.0.1:65535"))
    describe "addresses" $ do
        it "parses IPv4 with a port" $ do
            (renderAddress <$> parseAddress "192.168.1.20:4433") `shouldBe` Just "192.168.1.20:4433"
            (renderAddress <$> parseAddress "0.0.0.0:0") `shouldBe` Just "0.0.0.0:0"
            (renderAddress <$> parseAddress "255.255.255.255:65535") `shouldBe` Just "255.255.255.255:65535"
        it "parses IPv6 in brackets with a port, and writes it in the shortest form (RFC 5952)" $
            mapM_
                (\(input, shown) -> (input, renderAddress <$> parseAddress input) `shouldBe` (input, Just shown))
                [ ("[fe80::1]:4433", "[fe80::1]:4433")
                , ("[::]:4433", "[::]:4433")
                , ("[::1]:65535", "[::1]:65535")
                , ("[FE80:0:0:0:0:0:0:0001]:1", "[fe80::1]:1")
                , ("[1:2:3:4:5:6:7:8]:1", "[1:2:3:4:5:6:7:8]:1")
                , ("[1::]:1", "[1::]:1")
                , ("[2001:db8:0:0:1:0:0:1]:1", "[2001:db8::1:0:0:1]:1")
                , ("[2001:db8:0:0:0:1:0:0]:1", "[2001:db8::1:0:0]:1")
                , ("[2001:db8:0:1:1:1:1:1]:1", "[2001:db8:0:1:1:1:1:1]:1")
                , ("[2001:db8::]:0", "[2001:db8::]:0")
                ]
        it "reads back every address it writes" $
            forAll ((,) <$> vectorOf 8 group <*> choose (0, 65535)) \(groups, port) ->
                let
                    ip = BS.pack (concatMap (\g -> [fromIntegral (g `div` 256), fromIntegral (g `mod` 256)]) groups)
                    address = mkAddress ip port
                in
                    cover 20 (length (filter (== 0) groups) >= 2) "zero runs" $
                        (address >>= parseAddress . renderAddress) === address
        it "refuses what is not an IPv4 or bracketed IPv6 address with a port" $
            mapM_
                (\t -> (t, parseAddress t) `shouldBe` (t, Nothing))
                [ "192.168.1.20"
                , "192.168.1.256:1"
                , "192.168.1:1"
                , "1.2.3.4.5:1"
                , "1.2.3.4:65536"
                , "1.2.3.4:"
                , ":1"
                , "a.b.c.d:1"
                , "1.2.3.4:-1"
                , " 1.2.3.4:1"
                , "01.2.3.4:1"
                , ""
                , "[fe80::1]"
                , "fe80::1:4433"
                , "[fe80::1]:"
                , "[fe80::1]:65536"
                , "[1::2::3]:1"
                , "[12345::1]:1"
                , "[1:2:3:4:5:6:7:8:9]:1"
                , "[1:2:3:4:5:6:7]:1"
                , "[1:2:3:4:5:6:7:8::]:1"
                , "[::1:2:3:4:5:6:7:8]:1"
                , "[fe80::1%eth0]:1"
                , "[::ffff:1.2.3.4]:1"
                , "[]:1"
                , "[:1]:1"
                , "[1:]:1"
                , "[:::]:1"
                , "[g::1]:1"
                , "[::1]:01"
                ]
        it "makes an address only from 4 or 16 bytes" $ do
            map (\n -> mkAddress (BS.replicate n 1) 1 /= Nothing) [0, 3, 4, 5, 15, 16, 17]
                `shouldBe` [False, False, True, False, False, True, False]
    describe "frames" $ do
        it "prefixes the length and reads it back" $ do
            framed (BS.pack [1, 2, 3]) `shouldBe` Just (BS.pack [0, 0, 0, 3, 1, 2, 3])
            frameLength (BS.pack [0, 0, 1, 0]) `shouldBe` Just 256
        it "NFR-SEC-014 refuses lengths beyond the maximum, but not the maximum itself" $ do
            frameLength (BS.pack [0x01, 0x00, 0x00, 0x00]) `shouldBe` Just maxMessage
            frameLength (BS.pack [0x01, 0x00, 0x00, 0x01]) `shouldBe` Nothing
            frameLength (BS.pack [0xff, 0xff, 0xff, 0xff]) `shouldBe` Nothing
            frameLength (BS.pack [0, 0, 1]) `shouldBe` Nothing
            framed (BS.replicate (maxMessage + 1) 0) `shouldBe` Nothing
