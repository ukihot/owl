{- | 読み取りモデル：hushway の通信の様子（設計書 11.7.1・9.9.4 の @Telemetry@）と、owl 自身が行った正本の確認（9.4・9.5）。

hushway から届いた出来事と正本の確認を畳み込み、状態（待受中・届かない・止まった）・認証済みの端末・最近の出来事の行を持つ。
業務上の記録ではなく、保存しない。秘密（Exporter の値・証明）は型の上で含まない。
-}
module Query.NetworkPulse
    ( Telemetry (..)
    , ConnNo (..)
    , ConnRole (..)
    , RejectKind (..)
    , TrustCheck (..)
    , IoFailure (..)
    , LinkStatus (..)
    , EngineStop (..)
    , ListenFailure (..)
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


-- | 認証の拒否の理由。@LocalDeclined@ は owl が証明を出さなかった（未登録の端末など、設計書 9.9.4）。
data RejectKind = ProtocolViolation | LocalOutOfOrder | LocalRefused | PeerRefused | LocalDeclined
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
    | -- | owl 自身が行った正本の確認（hushway からは届かない）
      Checked TrustCheck
    deriving stock (Eq, Show)


-- | 正本を開いたとき・保存したときの確認（9.4.2・9.4.3・9.5.3）。確かめていないことを確かめたとは言わない。
data TrustCheck
    = -- | すべての Tx の TxDigest と、親の TxDigest の連鎖が一致した（Tx の数）
      ChainVerified Int
    | -- | 自端末の Manifest（seq）の末端と Tx の数が一致した（末端の数）
      ManifestMatched Word64 Int
    | -- | Manifest の番号が、以前に受け入れた番号より古くない
      NoRollback
    | -- | 自端末の Manifest の番号（実際・以前に受け入れた番号）
      RollbackSuspected Word64 Word64
    | -- | 受け入れた番号の記録を読めず、巻き戻しを確かめられない
      RollbackUndetectable
    | -- | Manifest との不一致の数。照会だけができる
      IntegrityBroken Int
    | -- | Manifest の更新の前に保存された Tx の数
      PendingFound Int
    | -- | 帳簿に含めない Tx の数
      UnreachableFound Int
    | -- | 中断した保存の残骸の数
      LeftoversFound Int
    | -- | すべての保存オブジェクトを復号し、署名を検証した（オブジェクトの数）
      SignaturesVerified Int
    | -- | Tx を保存した（Manifest の seq・TxDigest の先頭）
      TxSealed Word64 Text
    deriving stock (Eq, Show)


data LinkStatus = EngineAbsent | Online | Unreachable IoFailure | EngineLost EngineStop
    deriving stock (Eq, Show)


-- | hushway が動いていない理由。hushway 自身は知らせられないので owl が判断する。
data EngineStop
    = -- | 実行ファイルがない、またはこの OS で IPC の口がない
      EngineMissing
    | -- | 待受を始められない（hushway が知らせた）
      ListenFailed ListenFailure
    | -- | プロセスの停止・IPC の断絶
      EngineCrashed
    | -- | IPC の確認（クライアントの PID・版・トークン）に失敗した
      EngineUntrusted
    | -- | 端末の Peer ID を読めない（作り直すと他の端末から別の端末に見えるので、起動しない）
      PeerIdUnreadable
    deriving stock (Eq, Show)


data ListenFailure
    = AddressInUse
    | AddressNotAvailable
    | PermissionDenied
    | TlsFailure
    | OtherListenFailure
    deriving stock (Eq, Show)


data PulseLine = PulseLine {
    lineTelemetry :: Telemetry
    , lineCount :: Int
    , lineAt :: UTCTime
    }
    deriving stock (Eq, Show)


data NetworkPulseView = NetworkPulseView {
    pulseLink :: LinkStatus
    , pulseAddress :: Maybe Text
    , pulsePeers :: Map ConnNo UUID
    , pulseLines :: [PulseLine]
    }
    deriving stock (Eq, Show)


-- | 持つ行の数の上限。
maxLines :: Int
maxLines = 10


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


-- | owl が hushway を失った（起動できない・停止した）。
loseEngine :: EngineStop -> NetworkPulseView -> NetworkPulseView
loseEngine stop v = v {pulseLink = EngineLost stop, pulsePeers = Map.empty}


-- | ネットワークそのものに届かない失敗か（一つの相手からの拒否は含めない）。
isNetworkGone :: IoFailure -> Bool
isNetworkGone = \case
    NetworkDown -> True
    NetworkUnreachable -> True
    HostUnreachable -> False
    ConnectionReset -> False
    OtherIoFailure -> False
