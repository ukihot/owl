{- | 起動の組み立て（composition root）：引数を読み、この端末の Peer ID を読み、画面を開くか、
画面を開かないサブコマンド（同期のプロセス・検査・バックアップなど）を実行する。画面を開くときは通信の表示に何を流すかと、
探索検索の索引を作る部品を決める。

hushway の起動・監督は基盤層（'Infrastructure.Engine'）が担い、画面は届いた出来事を表示するだけ。
Peer 認証は Membership に基づく（'membershipAuthenticator'。設計書 9.10.2）。
-}
module Main (main) where

import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist, exeExtension)
import System.Environment (getArgs, getExecutablePath, lookupEnv)
import System.Exit (exitWith)
import System.FilePath (replaceFileName, (<.>))

import Domain.Shared.Actor (declaredUser)
import Infrastructure.Crypto.KeyStore (osKeyStore)
import Infrastructure.Device (DeviceError (..), deviceFile, loadPeerId)
import Infrastructure.Engine
    ( EngineConfig (..)
    , EngineEvents (..)
    , watchBook
    , withEngine
    )
import Infrastructure.Ipc.Message (Address, parseAddress)
import Infrastructure.Membership (membershipAuthenticator)
import Infrastructure.NetworkDemo (runNetworkDemo)
import Infrastructure.Shittaka (exploreOnce, withSearch)
import Infrastructure.Sync.Handler (bookSyncHandler, discoveryValue)
import Infrastructure.Sync.Serve (serveBook)
import Interface.Cli
    ( Invocation (..)
    , Launch (..)
    , LaunchError (..)
    , NetworkChoice (..)
    , Service (..)
    , parseInvocation
    )
import Interface.Maintenance
    ( runEvidenceFetch
    , runExploration
    , runMaintenance
    , runPeerCommand
    , runService
    )
import Interface.Presenter.Network.Pulse (Source (..))
import Interface.Tui (NetworkFeed (..), failDevice, failLaunch, runTui)
import Interface.Utf8 (forceUtf8)
import Query.NetworkPulse (EngineStop, Telemetry)


main :: IO ()
main = do
    forceUtf8
    invocation <- either failLaunch pure . parseInvocation =<< getArgs
    peer <-
        deviceFile >>= loadPeerId >>= \case
            Right p -> pure p
            Left (DeviceIdUnreadable path) -> failDevice path
            Left (DeviceIdNotSaved path) -> failDevice path
    case invocation of
        OpenTui launch -> do
            exists <- doesDirectoryExist (launchBook launch)
            if exists then openTui peer launch else failLaunch (UnknownCommand (launchBook launch))
        ServeBook service -> do
            config <- engineConfig peer (serviceBook service) (serviceListen service) (serviceDial service)
            runService (serveBook osKeyStore (serviceBook service) config) >>= exitWith
        StartSync service -> do
            -- 読めないアドレスは、プロセスを起動する前に断る
            traverse_ address (serviceListen service : serviceDial service)
            exe <- hushwayPath
            runMaintenance exe osKeyStore peer invocation >>= exitWith
        Peers book action -> do
            exe <- hushwayPath
            runPeerCommand exe osKeyStore peer book action >>= exitWith
        FetchEvidence book disk evidence from dial -> do
            exe <- hushwayPath
            runEvidenceFetch exe osKeyStore peer book disk evidence from dial >>= exitWith
        ExploreBook book text limit -> do
            exe <- shittakaPath
            runExploration osKeyStore peer book text limit (exploreOnce exe) >>= exitWith
        other -> do
            exe <- hushwayPath
            runMaintenance exe osKeyStore peer other >>= exitWith


openTui :: UUID -> Launch -> IO ()
openTui peer launch = do
    feed <- case launchNetwork launch of
        NetworkOff -> pure (NetworkFeed Live \_ _ -> pure ())
        NetworkDemo -> pure (NetworkFeed Demo \heard _ -> runNetworkDemo heard)
        NetworkLive listen dial -> do
            config <- engineConfig peer (launchBook launch) listen dial
            pure (NetworkFeed Live (live config (launchBook launch)))
    -- 探索検索の索引は画面の裏で作る（準備の間は右下に進み具合を示す）
    exe <- shittakaPath
    runTui feed (withSearch exe) osKeyStore peer (launchBook launch)


address :: Text -> IO Address
address t = maybe (failLaunch (BadAddress t)) pure (parseAddress t)


-- | hushway を監督しながら、この端末の Manifest の更新を 2 秒ごとに告知する（画面を閉じると止まる）。
live :: EngineConfig -> FilePath -> (Telemetry -> IO ()) -> (EngineStop -> IO ()) -> IO ()
live config book heard lost =
    withEngine config (EngineEvents heard lost) (watchBook osKeyStore 2000000 book (enginePeer config))


engineConfig :: UUID -> FilePath -> Text -> [Text] -> IO EngineConfig
engineConfig peer book listen dial = do
    exe <- hushwayPath
    listenAt <- address listen
    dialAt <- traverse address dial
    discovery <- discoveryValue osKeyStore book peer (declaredUser "owner")
    pure
        ( EngineConfig
            exe
            peer
            listenAt
            dialAt
            (membershipAuthenticator osKeyStore book peer)
            discovery
            (bookSyncHandler osKeyStore book peer (declaredUser "owner"))
        )


-- | 環境変数 @OWL_HUSHWAY@、なければ owl と同じフォルダの hushway。
hushwayPath :: IO FilePath
hushwayPath = componentPath "OWL_HUSHWAY" "hushway"


-- | 環境変数 @OWL_SHITTAKA@、なければ owl と同じフォルダの shittaka。
shittakaPath :: IO FilePath
shittakaPath = componentPath "OWL_SHITTAKA" "shittaka"


-- | 環境変数 @variable@ の場所、なければ owl と同じフォルダの @name@。
componentPath :: String -> String -> IO FilePath
componentPath variable name =
    lookupEnv variable >>= \case
        Just path -> pure path
        Nothing -> (`replaceFileName` (name <.> exeExtension)) <$> getExecutablePath
