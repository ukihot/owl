{- | 読み取りモデル：hushway の通信の様子（設計書 11.7.1・9.9.4 の @Telemetry@）。

hushway から届いた出来事を畳み込み、状態（待受中・届かない・止まった）・認証済みの端末・最近の出来事の行を持つ。
業務上の記録ではなく、保存しない。秘密（Exporter の値・証明）は型の上で含まない。
-}
module Owl.Query.NetworkPulse
    ( Telemetry (..)
    , ConnNo (..)
    , ConnRole (..)
    , RejectKind (..)
    , IoFailure (..)
    , LinkStatus (..)
    , PulseLine (..)
    , NetworkPulseView (..)
    , emptyPulse
    , observe
    , loseEngine
    , maxLines
    )
where

import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Data.Word (Word64)

import Data.Map.Strict qualified as Map


newtype ConnNo = ConnNo Word64
    deriving stock (Eq, Ord, Show)


data ConnRole = Dialer | Listener
    deriving stock (Eq, Show)


data RejectKind = ProtocolViolation | LocalOutOfOrder | LocalRefused | PeerRefused
    deriving stock (Eq, Show)


data IoFailure = NetworkDown | NetworkUnreachable | HostUnreachable | ConnectionReset | OtherIoFailure
    deriving stock (Eq, Show)


data Telemetry
    = Listening Text
    | Dialing ConnNo Text
    | Incoming ConnNo Text
    | DialFailed Text
    | TooManyConnections Text
    | Established ConnNo ConnRole
    | Authenticated ConnNo UUID
    | AuthRejected ConnNo RejectKind
    | StreamRefused ConnNo Word64
    | Closed ConnNo
    | SendFailed IoFailure
    | ReceiveFailed IoFailure
    | -- | 自端末の Manifest の更新を告知した（seq・直接知らせた端末の数）
      Announced Word64 Int
    | -- | 他の端末の Manifest の更新を告知された（告知した端末・seq）
      GossipHeard ConnNo UUID Word64
    | GossipRefused ConnNo
    | StreamBlocked ConnNo Word64
    deriving stock (Eq, Show)


data LinkStatus = EngineAbsent | Online | Unreachable IoFailure | EngineLost
    deriving stock (Eq, Show)


data PulseLine = PulseLine
    { lineTelemetry :: Telemetry
    , lineCount :: Int
    , lineAt :: UTCTime
    }
    deriving stock (Eq, Show)


data NetworkPulseView = NetworkPulseView
    { pulseLink :: LinkStatus
    , pulseAddress :: Maybe Text
    , pulsePeers :: Map ConnNo UUID
    , pulseLines :: [PulseLine]
    }
    deriving stock (Eq, Show)


-- | 持つ行の数の上限。
maxLines :: Int
maxLines = 6


-- | hushway から何も届いていない状態。待受を確かめるまでは動いていないとみなす。
emptyPulse :: NetworkPulseView
emptyPulse = NetworkPulseView EngineAbsent Nothing Map.empty []


-- | 届いた出来事を反映する。
observe :: UTCTime -> Telemetry -> NetworkPulseView -> NetworkPulseView
observe now tel v = withLine (linked v)
    where
        linked = case tel of
            Listening addr -> const (NetworkPulseView Online (Just addr) Map.empty [])
            SendFailed failure | isNetworkGone failure -> relink (Unreachable failure)
            Established _ _ -> recover
            Incoming _ _ -> recover
            GossipHeard {} -> recover
            Authenticated conn peer -> recover . withPeers (Map.insert conn peer)
            Closed conn -> withPeers (Map.delete conn)
            _ -> id
        withLine w = w {pulseLines = addLine (pulseLines v)}
        addLine ls =
            let
                (same, others) = partition ((== tel) . lineTelemetry) ls
                count = 1 + sum (map lineCount same)
            in
                lastN maxLines (others <> [PulseLine tel count now])
        relink status w = case pulseLink w of
            Online -> w {pulseLink = status}
            Unreachable _ -> w {pulseLink = status}
            _ -> w
        recover w = case pulseLink w of
            Unreachable _ -> w {pulseLink = Online}
            _ -> w
        withPeers f w = w {pulsePeers = f (pulsePeers w)}
        lastN n xs = drop (length xs - n) xs


-- | owl が hushway との IPC を失った（プロセスの停止など）。hushway 自身は知らせられないので owl が判断する。
loseEngine :: NetworkPulseView -> NetworkPulseView
loseEngine v = v {pulseLink = EngineLost, pulsePeers = Map.empty}


-- | ネットワークそのものに届かない失敗か（一つの相手からの拒否は含めない）。
isNetworkGone :: IoFailure -> Bool
isNetworkGone = \case
    NetworkDown -> True
    NetworkUnreachable -> True
    HostUnreachable -> False
    ConnectionReset -> False
    OtherIoFailure -> False
