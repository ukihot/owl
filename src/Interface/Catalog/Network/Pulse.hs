{-# LANGUAGE TemplateHaskell #-}

{- | 文言：右下に流す通信の表示（設計書 11.7.1）。記号は言語によらない。
文言の正本は @messages/network/pulse/@ の JSON 定義。
-}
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
import Haraglide.Locale (Locale)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Interface.Catalog.Language (Language, localeOf)
import Query.NetworkPulse


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/network/pulse"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 状態の行。
data StatusText
    = ListeningWith (Maybe Text) Int
    | UnreachableWith IoFailure
    | NotRunning
    | Stopped EngineStop
    deriving stock (Eq, Show)


statusText :: Language -> Bool -> StatusText -> Text
statusText lang demo status = prefix <> "hushway · " <> body
    where
        locale = localeOf lang
        prefix
            | demo = statusDemoPrefix locale <> " "
            | otherwise = mempty
        body = case status of
            ListeningWith addr peers -> listening <> " · " <> peersText
                where
                    listening = maybe (statusListening locale) (statusListeningOn locale) addr
                    peersText
                        | peers == 1 = statusPeersOne locale peers
                        | otherwise = statusPeersOther locale peers
            UnreachableWith failure -> failureText locale failure <> offline
            NotRunning -> statusNotRunning locale <> offline
            Stopped stop -> stopText locale stop <> offline
        offline = " — " <> statusOffline locale


telemetryText :: Language -> Telemetry -> Text
telemetryText lang = \case
    Listening addr -> telemetryListening locale addr
    Dialing _ addr -> telemetryDialing locale addr
    Incoming _ addr -> telemetryIncoming locale addr
    DialFailed addr -> telemetryDialFailed locale addr
    TooManyConnections addr -> telemetryTooManyConnections locale addr
    Established c Dialer -> telemetryEstablishedDialer locale (conn c)
    Established c Listener -> telemetryEstablishedListener locale (conn c)
    Authenticated c peer -> telemetryAuthenticated locale (conn c) (short peer)
    AuthRejected c reason -> conn c <> " " <> rejectText locale reason
    StreamRefused c stream -> telemetryStreamRefused locale (conn c) (toInteger stream)
    Closed c -> telemetryClosed locale (conn c)
    SendFailed failure -> telemetrySendFailed locale (failureText locale failure)
    ReceiveFailed failure -> telemetryReceiveFailed locale (failureText locale failure)
    Announced n peers
        | peers == 1 -> telemetryAnnouncedOne locale (toInteger n) peers
        | otherwise -> telemetryAnnouncedOther locale (toInteger n) peers
    GossipHeard c peer n -> telemetryGossipHeard locale (conn c) (toInteger n) (short peer)
    GossipRefused c -> telemetryGossipRefused locale (conn c)
    StreamBlocked c stream -> telemetryStreamBlocked locale (conn c) (toInteger stream)
    Checked check -> checkText locale check
    where
        locale = localeOf lang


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


stopText :: Locale -> EngineStop -> Text
stopText locale = \case
    EngineMissing -> stopEngineMissing locale
    ListenFailed failure -> stopListenFailed locale (listenFailureText locale failure)
    EngineCrashed -> stopEngineCrashed locale
    EngineUntrusted -> stopEngineUntrusted locale
    PeerIdUnreadable -> stopPeerIdUnreadable locale


listenFailureText :: Locale -> ListenFailure -> Text
listenFailureText locale = \case
    AddressInUse -> stopListenFailureAddressInUse locale
    AddressNotAvailable -> stopListenFailureAddressNotAvailable locale
    PermissionDenied -> stopListenFailurePermissionDenied locale
    TlsFailure -> stopListenFailureTlsFailure locale
    OtherListenFailure -> stopListenFailureOther locale


rejectText :: Locale -> RejectKind -> Text
rejectText locale = \case
    ProtocolViolation -> rejectProtocolViolation locale
    LocalOutOfOrder -> rejectLocalOutOfOrder locale
    LocalRefused -> rejectLocalRefused locale
    PeerRefused -> rejectPeerRefused locale
    LocalDeclined -> rejectLocalDeclined locale


checkText :: Locale -> TrustCheck -> Text
checkText locale = \case
    ChainVerified n -> checkChainVerified locale n
    ManifestMatched n tips -> checkManifestMatched locale (toInteger n) tips
    NoRollback -> checkNoRollback locale
    RollbackSuspected now before -> checkRollbackSuspected locale (toInteger before) (toInteger now)
    RollbackUndetectable -> checkRollbackUndetectable locale
    IntegrityBroken n -> checkIntegrityBroken locale n
    PendingFound n -> checkPendingFound locale n
    UnreachableFound n -> checkUnreachableFound locale n
    LeftoversFound n -> checkLeftoversFound locale n
    SignaturesVerified n -> checkSignaturesVerified locale n
    TxSealed n digest -> checkTxSealed locale digest (toInteger n)


failureText :: Locale -> IoFailure -> Text
failureText locale = \case
    NetworkDown -> failureNetworkDown locale
    NetworkUnreachable -> failureNetworkUnreachable locale
    HostUnreachable -> failureHostUnreachable locale
    ConnectionReset -> failureConnectionReset locale
    OtherIoFailure -> failureOther locale


conn :: ConnNo -> Text
conn (ConnNo n) = "#" <> T.show n


short :: UUID -> Text
short = T.take 8 . UUID.toText
