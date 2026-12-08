-- | 読み取りモデル：hushway の通信の様子（FR-SYN-009, NFR-LOC-001, NFR-REL-005）。
module Owl.Query.NetworkPulseSpec (spec) where

import Data.List (nub)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Data.UUID.Types (UUID, fromWords)
import Test.Hspec
import Test.QuickCheck (Gen, checkCoverage, cover, elements, forAll, listOf, (===))

import Data.Map.Strict qualified as Map

import Owl.Query.NetworkPulse


t0 :: UTCTime
t0 = UTCTime (fromGregorian 2027 1 4) 0


at :: Int -> UTCTime
at s = addUTCTime (fromIntegral s) t0


peerA, peerB :: UUID
peerA = fromWords 0xa1a1a1a1 0 0 1
peerB = fromWords 0xb0b0b0b0 0 0 2


-- | 時刻を 1 秒ずつ進めながら順に観測する。
observeAll :: [Telemetry] -> NetworkPulseView
observeAll = foldl' (\v (i, tel) -> observe (at i) tel v) emptyPulse . zip [0 ..]


listening :: Telemetry
listening = Listening "0.0.0.0:4433"


telemetries :: Gen Telemetry
telemetries =
    elements
        [ listening
        , Dialing (ConnNo 0) "192.168.1.20:4433"
        , Incoming (ConnNo 1) "192.168.1.12:51820"
        , Established (ConnNo 0) Dialer
        , Authenticated (ConnNo 0) peerA
        , Authenticated (ConnNo 1) peerB
        , AuthRejected (ConnNo 2) LocalRefused
        , Closed (ConnNo 0)
        , Closed (ConnNo 1)
        , SendFailed NetworkUnreachable
        , ReceiveFailed ConnectionReset
        , Announced 3 2
        , GossipHeard (ConnNo 1) peerB 4
        ]


spec :: Spec
spec = describe "NetworkPulse" $ do
    describe "the link" $ do
        it "NFR-REL-005 is not online before hushway says it listens" $ do
            pulseLink emptyPulse `shouldBe` EngineAbsent
            pulseLink (observeAll [Established (ConnNo 0) Dialer, Authenticated (ConnNo 0) peerA])
                `shouldBe` EngineAbsent
        it "FR-SYN-009 is online once hushway listens, and remembers where" $ do
            let
                v = observeAll [listening]
            pulseLink v `shouldBe` Online
            pulseAddress v `shouldBe` Just "0.0.0.0:4433"
        it "NFR-LOC-001 becomes unreachable when the network is gone" $ do
            pulseLink (observeAll [listening, SendFailed NetworkUnreachable])
                `shouldBe` Unreachable NetworkUnreachable
            pulseLink (observeAll [listening, SendFailed NetworkDown]) `shouldBe` Unreachable NetworkDown
        it "a reset from one peer does not mean the network is gone" $ do
            pulseLink (observeAll [listening, ReceiveFailed ConnectionReset]) `shouldBe` Online
            pulseLink (observeAll [listening, SendFailed HostUnreachable]) `shouldBe` Online
        it "recovers only on evidence that traffic flows again" $ do
            let
                down = [listening, SendFailed NetworkUnreachable]
            pulseLink (observeAll (down <> [Dialing (ConnNo 3) "192.168.1.20:4433"]))
                `shouldBe` Unreachable NetworkUnreachable
            pulseLink (observeAll (down <> [Closed (ConnNo 0)])) `shouldBe` Unreachable NetworkUnreachable
            pulseLink (observeAll (down <> [Established (ConnNo 3) Dialer])) `shouldBe` Online
            pulseLink (observeAll (down <> [Incoming (ConnNo 3) "192.168.1.12:1"])) `shouldBe` Online
            pulseLink (observeAll (down <> [Authenticated (ConnNo 0) peerA])) `shouldBe` Online
        it "FR-SYN-009 recovers on gossip heard from a peer, not on our own announcement" $ do
            let
                down = [listening, SendFailed NetworkUnreachable]
            pulseLink (observeAll (down <> [GossipHeard (ConnNo 0) peerA 7])) `shouldBe` Online
            pulseLink (observeAll (down <> [Announced 7 2])) `shouldBe` Unreachable NetworkUnreachable
            pulseLink (observeAll (down <> [GossipRefused (ConnNo 0)]))
                `shouldBe` Unreachable NetworkUnreachable
            pulseLink (observeAll (down <> [StreamBlocked (ConnNo 0) 2]))
                `shouldBe` Unreachable NetworkUnreachable
        it "NFR-REL-005 shows a lost engine as stopped and forgets its peers" $ do
            let
                v = loseEngine EngineCrashed (observeAll [listening, Authenticated (ConnNo 0) peerA])
            pulseLink v `shouldBe` EngineLost EngineCrashed
            pulsePeers v `shouldBe` Map.empty
            pulseLink (observe (at 9) (Established (ConnNo 0) Dialer) v) `shouldBe` EngineLost EngineCrashed
            pulseLink (observe (at 9) listening v) `shouldBe` Online
        it "NFR-REL-005 keeps why the engine stopped, even before it ever listened" $
            map
                (\stop -> pulseLink (loseEngine stop emptyPulse))
                [EngineMissing, ListenFailed AddressInUse, EngineCrashed, EngineUntrusted]
                `shouldBe` map EngineLost [EngineMissing, ListenFailed AddressInUse, EngineCrashed, EngineUntrusted]
        it "a restarted engine starts without peers" $
            pulsePeers (observeAll [listening, Authenticated (ConnNo 0) peerA, listening]) `shouldBe` Map.empty
    describe "the peers" $ do
        it "FR-SYN-009 counts authenticated connections until they close" $ do
            let
                v = observeAll [listening, Authenticated (ConnNo 0) peerA, Authenticated (ConnNo 1) peerB]
            pulsePeers v `shouldBe` Map.fromList [(ConnNo 0, peerA), (ConnNo 1, peerB)]
            pulsePeers (observe (at 9) (Closed (ConnNo 0)) v) `shouldBe` Map.fromList [(ConnNo 1, peerB)]
        it "a rejected or merely established connection is not a peer" $
            pulsePeers
                (observeAll [listening, Established (ConnNo 0) Dialer, AuthRejected (ConnNo 1) PeerRefused])
                `shouldBe` Map.empty
    describe "the lines" $ do
        it "keeps events oldest first with the time they were seen" $
            map
                (\l -> (lineTelemetry l, lineCount l, lineAt l))
                (pulseLines (observeAll [listening, Closed (ConnNo 0)]))
                `shouldBe` [(listening, 1, at 0), (Closed (ConnNo 0), 1, at 1)]
        it "folds a repeated event into one line, counted and moved to the newest" $ do
            let
                v =
                    observeAll
                        [ReceiveFailed ConnectionReset, Closed (ConnNo 0), ReceiveFailed ConnectionReset]
            map (\l -> (lineTelemetry l, lineCount l, lineAt l)) (pulseLines v)
                `shouldBe` [(Closed (ConnNo 0), 1, at 1), (ReceiveFailed ConnectionReset, 2, at 2)]
        it "drops the oldest lines beyond the limit" $ do
            let
                v = observeAll [Closed (ConnNo n) | n <- [0 .. 9]]
            map lineTelemetry (pulseLines v)
                `shouldBe` [Closed (ConnNo n) | n <- [10 - fromIntegral maxLines .. 9]]
        it "never holds more than the limit nor the same event twice" $
            checkCoverage $
                forAll (listOf telemetries) $ \tels ->
                    let
                        ls = map lineTelemetry (pulseLines (observeAll tels))
                    in
                        cover 30 (length (nub tels) < length tels) "repeats"
                            . cover 10 (length (nub tels) > maxLines) "beyond the limit"
                            $ (length ls <= maxLines, nub ls) === (True, ls)
        it "counts every occurrence while nothing is dropped" $
            forAll (listOf (elements few)) $ \tels ->
                let
                    ls = pulseLines (observeAll tels)
                in
                    [(lineTelemetry l, lineCount l) | l <- ls]
                        === [(tel, length (filter (== tel) tels)) | tel <- lastOccurrences tels]
    where
        few = [listening, Closed (ConnNo 0), SendFailed NetworkUnreachable, ReceiveFailed ConnectionReset]
        -- 最後に現れた順（古い順）
        lastOccurrences = reverse . nub . reverse
