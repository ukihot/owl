-- | プレゼンター：右下に流す通信の表示（FR-SYN-009, NFR-LOC-001, NFR-REL-005）。
module Interface.Presenter.Network.PulseSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (NominalDiffTime, UTCTime (..), addUTCTime)
import Data.UUID.Types (fromWords)
import Test.Hspec

import Data.Text qualified as T

import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Network.Pulse
import Query.NetworkPulse


t0 :: UTCTime
t0 = UTCTime (fromGregorian 2027 1 4) 0


later :: NominalDiffTime -> UTCTime
later s = addUTCTime s t0


heard :: [Telemetry] -> NetworkPulseView
heard = foldl' (flip (observe t0)) emptyPulse


listening :: Telemetry
listening = Listening "0.0.0.0:4433"


-- | 一つの出来事を観測し、@age@ 秒後に表示したときの行。
rowAt :: NominalDiffTime -> Telemetry -> [PulseRow]
rowAt age tel = panelRows (presentPulse English Live 6 (later age) 0 (heard [tel]))


statusOf :: NetworkPulseView -> PulseRow
statusOf = panelStatus . presentPulse English Live 6 t0 0


spec :: Spec
spec = describe "presentPulse" $ do
    describe "fading" $ do
        it "a line is fresh, then settles, fades, turns faint and disappears" $ do
            map pulseFade (rowAt 0 listening) `shouldBe` [Fresh]
            map pulseFade (rowAt 0.999 listening) `shouldBe` [Fresh]
            map pulseFade (rowAt 1 listening) `shouldBe` [Settled]
            map pulseFade (rowAt 2.999 listening) `shouldBe` [Settled]
            map pulseFade (rowAt 3 listening) `shouldBe` [Fading]
            map pulseFade (rowAt 5 listening) `shouldBe` [Faint]
            map pulseFade (rowAt 5.999 listening) `shouldBe` [Faint]
            rowAt 6 listening `shouldBe` []
        it "UX-019 stretches the fading over the chosen number of seconds" $ do
            let
                fades age = map pulseFade (panelRows (presentPulse English Live 30 (later age) 0 (heard [listening])))
            map fades [0, 4.999, 5, 14.999, 15, 24.999, 25, 29.999, 30]
                `shouldBe` [[Fresh], [Fresh], [Settled], [Settled], [Fading], [Fading], [Faint], [Faint], []]
        it "a line from the future (clock moved back) is shown fresh, not hidden" $
            map pulseFade (rowAt (-3) listening) `shouldBe` [Fresh]
        it "keeps the oldest line on top and the newest at the bottom" $ do
            let
                v = observe (later 1) (Closed (ConnNo 4)) (heard [listening])
            map pulseText (panelRows (presentPulse English Live 6 (later 1) 0 v))
                `shouldBe` ["listening on 0.0.0.0:4433", "#4 closed"]
    describe "wording" $ do
        it "FR-SYN-009 names each kind of event without anything secret" $ do
            let
                texts =
                    [ (Dialing (ConnNo 1) "192.168.1.20:4433", Calm, "dialing 192.168.1.20:4433")
                    , (Incoming (ConnNo 1) "192.168.1.12:51820", Calm, "incoming from 192.168.1.12:51820")
                    , (DialFailed "192.168.1.20:4433", Bad, "could not dial 192.168.1.20:4433")
                    , (TooManyConnections "192.168.1.9:1", Bad, "turned away 192.168.1.9:1: too many connections")
                    , (Established (ConnNo 2) Dialer, Calm, "#2 quic up as dialer")
                    , (Established (ConnNo 2) Listener, Calm, "#2 quic up as listener")
                    , (Authenticated (ConnNo 2) (fromWords 0xa1b2c3d4 0 0 1), Good, "#2 peer a1b2c3d4 authenticated")
                    , (AuthRejected (ConnNo 2) ProtocolViolation, Bad, "#2 peer broke the auth protocol")
                    , (AuthRejected (ConnNo 2) LocalOutOfOrder, Bad, "#2 owl answered out of order")
                    , (AuthRejected (ConnNo 2) LocalRefused, Bad, "#2 we refused the peer's proof")
                    , (AuthRejected (ConnNo 2) PeerRefused, Bad, "#2 the peer refused our proof")
                    , (AuthRejected (ConnNo 2) LocalDeclined, Bad, "#2 owl declined to authenticate")
                    , (StreamRefused (ConnNo 2) 4, Bad, "#2 closed: stream 4 before auth")
                    , (Closed (ConnNo 2), Calm, "#2 closed")
                    , (SendFailed NetworkUnreachable, Bad, "send failed: network unreachable")
                    , (SendFailed NetworkDown, Bad, "send failed: network down")
                    , (SendFailed HostUnreachable, Bad, "send failed: host unreachable")
                    , (ReceiveFailed ConnectionReset, Bad, "receive failed: connection reset")
                    , (ReceiveFailed OtherIoFailure, Bad, "receive failed: i/o error")
                    , (listening, Good, "listening on 0.0.0.0:4433")
                    , (Announced 7 1, Calm, "announced manifest #7 to 1 peer")
                    , (Announced 7 3, Calm, "announced manifest #7 to 3 peers")
                    ,
                        ( GossipHeard (ConnNo 2) (fromWords 0xa1b2c3d4 0 0 1) 9
                        , Calm
                        , "#2 peer a1b2c3d4 announced manifest #9"
                        )
                    , (GossipRefused (ConnNo 2), Bad, "#2 closed: unreadable gossip")
                    , (StreamBlocked (ConnNo 2) 6, Bad, "#2 closed: stream 6 blocked")
                    ]
            [(tel, pulseMood r, pulseText r) | (tel, _, _) <- texts, r <- rowAt 0 tel] `shouldBe` texts
        it "UX-019 uses the singular and plural forms correctly" $ do
            map pulseText (rowAt 0 (Checked (LeftoversFound 1)))
                `shouldBe` ["1 file left by an interrupted save"]
            map pulseText (rowAt 0 (Checked (LeftoversFound 2)))
                `shouldBe` ["2 files left by an interrupted save"]
            map pulseText (rowAt 0 (Checked (IntegrityBroken 1)))
                `shouldBe` ["1 mismatch with the manifest: view only"]
            map pulseText (rowAt 0 (Checked (ManifestMatched 7 1)))
                `shouldBe` ["manifest #7 matches: 1 tip and the tx count"]
            map pulseText (rowAt 0 (Checked (ManifestMatched 7 2)))
                `shouldBe` ["manifest #7 matches: 2 tips and the tx count"]
        it "shows how many times a folded event happened" $ do
            let
                v = foldl' (flip (observe t0)) emptyPulse (replicate 3 (ReceiveFailed ConnectionReset))
            map pulseText (panelRows (presentPulse English Live 6 t0 0 v))
                `shouldBe` ["receive failed: connection reset ×3"]
        it "every line has a glyph" $ do
            let
                rows = rowAt 0 (Closed (ConnNo 0)) <> rowAt 0 listening
            length rows `shouldBe` 2
            all (not . T.null . pulseGlyph) rows `shouldBe` True
    describe "the status line" $ do
        it "NFR-REL-005 does not claim to be online before hushway listens" $ do
            let
                s = statusOf emptyPulse
            (pulseMood s, pulseText s)
                `shouldBe` (Calm, "hushway · not running — bookkeeping continues offline")
        it "FR-SYN-009 shows where it listens and how many peers are authenticated" $ do
            pulseText (statusOf (heard [listening])) `shouldBe` "hushway · listening on 0.0.0.0:4433 · 0 peers"
            pulseText (statusOf (heard [listening, Authenticated (ConnNo 0) (fromWords 1 0 0 1)]))
                `shouldBe` "hushway · listening on 0.0.0.0:4433 · 1 peer"
            pulseMood (statusOf (heard [listening])) `shouldBe` Good
        it "NFR-LOC-001 says bookkeeping continues when the network is gone or hushway stopped" $ do
            let
                down = statusOf (heard [listening, SendFailed NetworkUnreachable])
            (pulseMood down, pulseText down)
                `shouldBe` (Bad, "hushway · network unreachable — bookkeeping continues offline")
            let
                lost = statusOf (loseEngine EngineCrashed (heard [listening]))
            (pulseMood lost, pulseText lost)
                `shouldBe` (Bad, "hushway · stopped — bookkeeping continues offline")
        it "NFR-REL-005 says why hushway is not running" $
            map
                (\stop -> pulseText (statusOf (loseEngine stop emptyPulse)))
                [ EngineMissing
                , ListenFailed AddressInUse
                , ListenFailed PermissionDenied
                , EngineUntrusted
                , PeerIdUnreadable
                ]
                `shouldBe` [ "hushway · not available — bookkeeping continues offline"
                           , "hushway · cannot listen: address in use — bookkeeping continues offline"
                           , "hushway · cannot listen: permission denied — bookkeeping continues offline"
                           , "hushway · refused: the handshake failed — bookkeeping continues offline"
                           , "hushway · device id unreadable — bookkeeping continues offline"
                           ]
        it "spins only while online" $ do
            let
                glyphs v = [pulseGlyph (panelStatus (presentPulse English Live 6 t0 f v)) | f <- [0 .. 9]]
            length (filter id (zipWith (/=) (glyphs (heard [listening])) (drop 1 (glyphs (heard [listening])))))
                `shouldBe` 9
            all (== "○") (glyphs emptyPulse) `shouldBe` True
            all (== "↯") (glyphs (heard [listening, SendFailed NetworkDown])) `shouldBe` True
            all (== "✗") (glyphs (loseEngine EngineCrashed (heard [listening]))) `shouldBe` True
        it "the status line never fades" $
            pulseFade (panelStatus (presentPulse English Live 6 (later 3600) 0 (heard [listening])))
                `shouldBe` Fresh
        it "UX-019 speaks Japanese when chosen" $ do
            pulseText (panelStatus (presentPulse Japanese Live 6 t0 0 (heard [listening])))
                `shouldSatisfy` T.isInfixOf "待受中"
            map pulseText (panelRows (presentPulse Japanese Live 6 t0 0 (heard [Closed (ConnNo 4)])))
                `shouldBe` ["#4 切断"]
            pulseText
                (panelStatus (presentPulse Japanese Live 6 t0 0 (loseEngine (ListenFailed AddressInUse) emptyPulse)))
                `shouldBe` "hushway · 待受できません：アドレスが使用中 — オフラインで記帳を続けられます"
        it "marks a demonstration feed so it is not taken for real traffic" $ do
            pulseText (panelStatus (presentPulse English Demo 6 t0 0 (heard [listening])))
                `shouldBe` "[demo] hushway · listening on 0.0.0.0:4433 · 0 peers"
            pulseText (panelStatus (presentPulse English Demo 6 t0 0 emptyPulse))
                `shouldBe` "[demo] hushway · not running — bookkeeping continues offline"
