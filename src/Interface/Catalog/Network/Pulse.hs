-- | 文言：右下に流す通信の表示（設計書 11.7.1）。記号は言語によらない。
module Interface.Catalog.Network.Pulse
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

import Interface.Catalog.Language (Language (..))
import Query.NetworkPulse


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
                    n -> T.show n <> " peers"
            UnreachableWith failure -> failureEn failure <> offlineEn
            NotRunning -> "not running" <> offlineEn
            Stopped stop -> stopEn stop <> offlineEn
    Japanese -> \demo status ->
        (if demo then "[デモ] " else mempty) <> "hushway · " <> case status of
            ListeningWith addr peers ->
                maybe "待受中" (<> " で待受中") addr <> " · 端末 " <> T.show peers <> " 台"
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
        StreamRefused c stream -> conn c <> " closed: stream " <> T.show stream <> " before auth"
        Closed c -> conn c <> " closed"
        SendFailed failure -> "send failed: " <> failureEn failure
        ReceiveFailed failure -> "receive failed: " <> failureEn failure
        Announced n 1 -> "announced manifest #" <> T.show n <> " to 1 peer"
        Announced n peers -> "announced manifest #" <> T.show n <> " to " <> T.show peers <> " peers"
        GossipHeard c peer n -> conn c <> " peer " <> short peer <> " announced manifest #" <> T.show n
        GossipRefused c -> conn c <> " closed: unreadable gossip"
        StreamBlocked c stream -> conn c <> " closed: stream " <> T.show stream <> " blocked"
        Checked check -> case check of
            ChainVerified n -> "verified " <> T.show n <> " tx: every TxDigest and parent link matches"
            ManifestMatched n tips -> "manifest #" <> T.show n <> " matches: " <> T.show tips <> " tip(s) and the tx count"
            NoRollback -> "no rollback: the manifest is not older than one seen before"
            RollbackSuspected now before ->
                "manifest #" <> T.show now <> " is older than #" <> T.show before <> " seen before: rolled back?"
            RollbackUndetectable -> "cannot check for rollback: the record of seen manifests is unreadable"
            IntegrityBroken n -> T.show n <> " mismatch(es) with the manifest: view only"
            PendingFound n -> T.show n <> " tx saved before the manifest: included on the next save"
            UnreachableFound n -> T.show n <> " stored tx not in the book: left out"
            LeftoversFound n -> T.show n <> " file(s) left by an interrupted save"
            SignaturesVerified n -> "signatures verified: " <> T.show n <> " tx decrypted and checked against the signer key"
            TxSealed n digest -> "tx sealed sha256:" <> digest <> "… · manifest #" <> T.show n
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
        StreamRefused c stream -> conn c <> " 切断：認証前のストリーム " <> T.show stream
        Closed c -> conn c <> " 切断"
        SendFailed failure -> "送信の失敗：" <> failureJa failure
        ReceiveFailed failure -> "受信の失敗：" <> failureJa failure
        Announced n peers -> "Manifest #" <> T.show n <> " を " <> T.show peers <> " 台に告知"
        GossipHeard c peer n -> conn c <> " 端末 " <> short peer <> " の Manifest #" <> T.show n <> " を受信"
        GossipRefused c -> conn c <> " 切断：読めない告知"
        StreamBlocked c stream -> conn c <> " 切断：ストリーム " <> T.show stream <> " が詰まった"
        Checked check -> case check of
            ChainVerified n -> "Tx " <> T.show n <> " 件を照合：TxDigest と親の連鎖が一致"
            ManifestMatched n tips -> "Manifest #" <> T.show n <> " を照合：末端 " <> T.show tips <> " 件と Tx の数が一致"
            NoRollback -> "巻き戻しなし：以前に受け入れた Manifest より古くない"
            RollbackSuspected now before -> "Manifest #" <> T.show now <> " は以前の #" <> T.show before <> " より古い：巻き戻しの疑い"
            RollbackUndetectable -> "巻き戻しを確かめられません：受け入れた番号の記録を読めない"
            IntegrityBroken n -> "Manifest との不一致 " <> T.show n <> " 件：照会のみ"
            PendingFound n -> "Manifest の更新前の Tx " <> T.show n <> " 件：次の保存で含める"
            UnreachableFound n -> "帳簿に含まれない Tx " <> T.show n <> " 件：除外"
            LeftoversFound n -> "中断した保存の残骸 " <> T.show n <> " 件"
            SignaturesVerified n -> "署名を検証：Tx " <> T.show n <> " 件を復号し、署名者の鍵と照合"
            TxSealed n digest -> "Tx を確定 sha256:" <> digest <> "… · Manifest #" <> T.show n


-- | 同じ出来事をまとめた回数。
timesText :: Int -> Text
timesText n = " ×" <> T.show n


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
    Checked check -> case check of
        ChainVerified _ -> "✓"
        ManifestMatched _ _ -> "✓"
        NoRollback -> "✓"
        TxSealed _ _ -> "✓"
        PendingFound _ -> "·"
        SignaturesVerified _ -> "✓"
        RollbackUndetectable -> "!"
        LeftoversFound _ -> "!"
        UnreachableFound _ -> "!"
        RollbackSuspected _ _ -> "✗"
        IntegrityBroken _ -> "✗"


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
conn (ConnNo n) = "#" <> T.show n


short :: UUID -> Text
short = T.take 8 . UUID.toText
