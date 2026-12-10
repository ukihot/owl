{- | プレゼンター：右下に流す通信の表示（設計書 11.7.1）。

読み取りモデル 'NetworkPulseView' と現在の時刻から、行の記号・文言・調子・薄さを決める。
行は届いてからの経過時間で薄くなり、利用者が選んだ秒数で消える。状態の行は薄くならない。
-}
module Owl.Interface.Presenter.Network.Pulse
    ( Source (..)
    , Mood (..)
    , Fade (..)
    , PulseRow (..)
    , PulsePanel (..)
    , presentPulse
    , spinner
    )
where

import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime)

import Data.Map.Strict qualified as Map

import Owl.Interface.Catalog.Language (Language)
import Owl.Interface.Catalog.Network.Pulse
import Owl.Query.NetworkPulse


-- | 本物の hushway か、表示を確かめるための偽の通信か。
data Source = Live | Demo
    deriving stock (Eq, Show)


data Mood = Good | Bad | Calm
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data Fade = Fresh | Settled | Fading | Faint
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data PulseRow = PulseRow
    { pulseGlyph :: Text
    , pulseText :: Text
    , pulseMood :: Mood
    , pulseFade :: Fade
    }
    deriving stock (Eq, Show)


data PulsePanel = PulsePanel
    { panelRows :: [PulseRow]
    , panelStatus :: PulseRow
    }
    deriving stock (Eq, Show)


{- | 時刻 @now@、スピナーのコマ @frame@ での表示。行は古い順（上が古く、下が新しい）。
行は @lifetime@ 秒で消え、その 1/6・1/2・5/6 で薄さが一段ずつ変わる。
-}
presentPulse
    :: Language -> Source -> NominalDiffTime -> UTCTime -> Int -> NetworkPulseView -> PulsePanel
presentPulse lang source lifetime now frame v =
    PulsePanel
        [ PulseRow (telemetryGlyph tel) (telemetryText lang tel <> times (lineCount l)) (mood tel) f
        | l <- pulseLines v
        , let
            tel = lineTelemetry l
        , Just f <- [fadeAt lifetime (diffUTCTime now (lineAt l))]
        ]
        (status lang source frame v)
    where
        times n
            | n > 1 = timesText n
            | otherwise = mempty


fadeAt :: NominalDiffTime -> NominalDiffTime -> Maybe Fade
fadeAt lifetime age
    | age < lifetime / 6 = Just Fresh
    | age < lifetime / 2 = Just Settled
    | age < lifetime * 5 / 6 = Just Fading
    | age < lifetime = Just Faint
    | otherwise = Nothing


status :: Language -> Source -> Int -> NetworkPulseView -> PulseRow
status lang source frame v = case pulseLink v of
    Online ->
        PulseRow (spinner frame) (say (ListeningWith (pulseAddress v) (Map.size (pulsePeers v)))) Good Fresh
    Unreachable failure -> PulseRow unreachableGlyph (say (UnreachableWith failure)) Bad Fresh
    EngineAbsent -> PulseRow absentGlyph (say NotRunning) Calm Fresh
    EngineLost stop -> PulseRow lostGlyph (say (Stopped stop)) Bad Fresh
    where
        say = statusText lang (source == Demo)


-- | コマ @frame@ のスピナーの記号。
spinner :: Int -> Text
spinner frame = case drop (frame `mod` length spinnerFrames) spinnerFrames of
    glyph : _ -> glyph
    [] -> absentGlyph


mood :: Telemetry -> Mood
mood = \case
    Listening _ -> Good
    Authenticated _ _ -> Good
    Dialing _ _ -> Calm
    Incoming _ _ -> Calm
    Established _ _ -> Calm
    Closed _ -> Calm
    Announced _ _ -> Calm
    GossipHeard {} -> Calm
    SendFailed _ -> Bad
    ReceiveFailed _ -> Bad
    DialFailed _ -> Bad
    TooManyConnections _ -> Bad
    AuthRejected _ _ -> Bad
    StreamRefused _ _ -> Bad
    GossipRefused _ -> Bad
    StreamBlocked _ _ -> Bad
    Checked check -> case check of
        ChainVerified _ -> Good
        ManifestMatched _ _ -> Good
        NoRollback -> Good
        TxSealed _ _ -> Good
        PendingFound _ -> Calm
        NotSignedYet -> Calm
        RollbackUndetectable -> Bad
        LeftoversFound _ -> Bad
        UnreachableFound _ -> Bad
        RollbackSuspected _ _ -> Bad
        IntegrityBroken _ -> Bad
