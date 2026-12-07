-- | 文言：右下に流す通信の表示（設計書 11.7.1）。記号は言語によらない。
module Owl.Interface.Catalog.Network.Pulse
    ( telemetryText
    , telemetryGlyph
    , timesText
    , statusText
    , StatusText (..)
    , spinnerFrames
    , absentGlyph
    , unreachableGlyph
    , lostGlyph
    )
where

import Data.Text (Text)
import Data.UUID.Types (UUID)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Query.NetworkPulse


-- | 状態の行。
data StatusText
    = ListeningWith (Maybe Text) Int
    | UnreachableWith IoFailure
    | NotRunning
    | Stopped EngineStop
    deriving stock (Eq, Show)


statusText :: Language -> Bool -> StatusText -> Text
statusText = \case
    English -> \demo status ->
        (if demo then "[demo] " else mempty) <> "hushway · " <> case status of
            ListeningWith addr peers ->
                maybe "listening" ("listening on " <>) addr <> " · " <> case peers of
                    1 -> "1 peer"
                    n -> number n <> " peers"
            UnreachableWith failure -> failureEn failure <> offlineEn
            NotRunning -> "not running" <> offlineEn
            Stopped stop -> stopEn stop <> offlineEn
    Japanese -> \demo status ->
        (if demo then "[デモ] " else mempty) <> "hushway · " <> case status of
            ListeningWith addr peers ->
                maybe "待受中" (<> " で待受中") addr <> " · 端末 " <> number peers <> " 台"
            UnreachableWith failure -> failureJa failure <> offlineJa
            NotRunning -> "起動していません" <> offlineJa
            Stopped stop -> stopJa stop <> offlineJa
    where
        stopEn = \case
            EngineMissing -> "not available"
            ListenFailed failure ->
                "cannot listen: " <> case failure of
                    AddressInUse -> "address in use"
                    AddressNotAvailable -> "address not available"
                    PermissionDenied -> "permission denied"
                    TlsFailure -> "tls setup failed"
                    OtherListenFailure -> "unknown failure"
            EngineCrashed -> "stopped"
            EngineUntrusted -> "refused: the handshake failed"
            PeerIdUnreadable -> "device id unreadable"
        stopJa = \case
            EngineMissing -> "使えません"
            ListenFailed failure ->
                "待受できません：" <> case failure of
                    AddressInUse -> "アドレスが使用中"
                    AddressNotAvailable -> "使えないアドレス"
                    PermissionDenied -> "権限がありません"
                    TlsFailure -> "TLS の準備に失敗"
                    OtherListenFailure -> "不明な失敗"
            EngineCrashed -> "停止しました"
            EngineUntrusted -> "拒否：IPC の確認に失敗"
            PeerIdUnreadable -> "端末 ID を読めません"
        offlineEn = " — bookkeeping continues offline"
        offlineJa = " — オフラインで記帳を続けられます"


telemetryText :: Language -> Telemetry -> Text
telemetryText = \case
    English -> \case
        Listening addr -> "listening on " <> addr
        Dialing _ addr -> "dialing " <> addr
        Incoming _ addr -> "incoming from " <> addr
        DialFailed addr -> "could not dial " <> addr
        TooManyConnections addr -> "turned away " <> addr <> ": too many connections"
        Established c Dialer -> conn c <> " quic up as dialer"
        Established c Listener -> conn c <> " quic up as listener"
        Authenticated c peer -> conn c <> " peer " <> short peer <> " authenticated"
        AuthRejected c reason ->
            conn c <> " " <> case reason of
                ProtocolViolation -> "peer broke the auth protocol"
                LocalOutOfOrder -> "owl answered out of order"
                LocalRefused -> "we refused the peer's proof"
                PeerRefused -> "the peer refused our proof"
                LocalDeclined -> "owl declined to authenticate"
        StreamRefused c stream -> conn c <> " closed: stream " <> number stream <> " before auth"
        Closed c -> conn c <> " closed"
        SendFailed failure -> "send failed: " <> failureEn failure
        ReceiveFailed failure -> "receive failed: " <> failureEn failure
        Announced n 1 -> "announced manifest #" <> number n <> " to 1 peer"
        Announced n peers -> "announced manifest #" <> number n <> " to " <> number peers <> " peers"
        GossipHeard c peer n -> conn c <> " peer " <> short peer <> " announced manifest #" <> number n
        GossipRefused c -> conn c <> " closed: unreadable gossip"
        StreamBlocked c stream -> conn c <> " closed: stream " <> number stream <> " blocked"
    Japanese -> \case
        Listening addr -> addr <> " で待受中"
        Dialing _ addr -> addr <> " に接続中"
        Incoming _ addr -> addr <> " から接続"
        DialFailed addr -> addr <> " に接続できません"
        TooManyConnections addr -> addr <> " を断りました：接続数が上限です"
        Established c Dialer -> conn c <> " QUIC 確立（接続側）"
        Established c Listener -> conn c <> " QUIC 確立（待受側）"
        Authenticated c peer -> conn c <> " 端末 " <> short peer <> " を認証"
        AuthRejected c reason ->
            conn c <> " " <> case reason of
                ProtocolViolation -> "相手が認証の手順に違反"
                LocalOutOfOrder -> "owl の応答の順序が不正"
                LocalRefused -> "相手の証明を拒否"
                PeerRefused -> "相手がこちらの証明を拒否"
                LocalDeclined -> "owl が認証を辞退"
        StreamRefused c stream -> conn c <> " 切断：認証前のストリーム " <> number stream
        Closed c -> conn c <> " 切断"
        SendFailed failure -> "送信の失敗：" <> failureJa failure
        ReceiveFailed failure -> "受信の失敗：" <> failureJa failure
        Announced n peers -> "Manifest #" <> number n <> " を " <> number peers <> " 台に告知"
        GossipHeard c peer n -> conn c <> " 端末 " <> short peer <> " の Manifest #" <> number n <> " を受信"
        GossipRefused c -> conn c <> " 切断：読めない告知"
        StreamBlocked c stream -> conn c <> " 切断：ストリーム " <> number stream <> " が詰まった"


-- | 同じ出来事をまとめた回数。
timesText :: Int -> Text
timesText n = " ×" <> number n


telemetryGlyph :: Telemetry -> Text
telemetryGlyph = \case
    Listening _ -> "✓"
    Authenticated _ _ -> "✓"
    Dialing _ _ -> "→"
    Announced _ _ -> "→"
    Incoming _ _ -> "←"
    GossipHeard {} -> "←"
    Established _ _ -> "·"
    Closed _ -> "·"
    SendFailed _ -> "↯"
    ReceiveFailed _ -> "↯"
    DialFailed _ -> "✗"
    TooManyConnections _ -> "✗"
    AuthRejected _ _ -> "✗"
    StreamRefused _ _ -> "✗"
    GossipRefused _ -> "✗"
    StreamBlocked _ _ -> "✗"


spinnerFrames :: [Text]
spinnerFrames = map T.singleton "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏"


absentGlyph, unreachableGlyph, lostGlyph :: Text
absentGlyph = "○"
unreachableGlyph = "↯"
lostGlyph = "✗"


failureEn :: IoFailure -> Text
failureEn = \case
    NetworkDown -> "network down"
    NetworkUnreachable -> "network unreachable"
    HostUnreachable -> "host unreachable"
    ConnectionReset -> "connection reset"
    OtherIoFailure -> "i/o error"


failureJa :: IoFailure -> Text
failureJa = \case
    NetworkDown -> "ネットワークが停止"
    NetworkUnreachable -> "ネットワークに届かない"
    HostUnreachable -> "相手に届かない"
    ConnectionReset -> "接続のリセット"
    OtherIoFailure -> "入出力の失敗"


conn :: ConnNo -> Text
conn (ConnNo n) = "#" <> number n


short :: UUID -> Text
short = T.take 8 . UUID.toText


number :: Show a => a -> Text
number = T.pack . show
