{- | 起動の組み立て（composition root）：引数を読み、この端末の Peer ID を読み、画面を開くか、
画面を開かないサブコマンド（検査・ロックの解除・バックアップ・復元）を実行する。画面を開くときは通信の表示に何を流すかを決める。

hushway の起動・監督は基盤層（'Infrastructure.Engine'）が担い、画面は届いた出来事を表示するだけ。
Organization・Membership（Phase 6・8）までは、どの端末にも証明を出さない（'unregistered'）。
-}
module Main (main) where

import Data.Text (Text)
import Data.UUID.Types (UUID)
import System.Directory (exeExtension)
import System.Environment (getArgs, getExecutablePath, lookupEnv)
import System.Exit (exitWith)
import System.FilePath (replaceFileName, (<.>))

import Infrastructure.Crypto.KeyStore (osKeyStore)
import Infrastructure.Device (DeviceError (..), deviceFile, loadPeerId)
import Infrastructure.Engine
    ( EngineConfig (..)
    , EngineEvents (..)
    , unregistered
    , watchBook
    , withEngine
    )
import Infrastructure.Ipc.Message (Address, parseAddress)
import Infrastructure.NetworkDemo (runNetworkDemo)
import Interface.Cli
    ( Invocation (..)
    , Launch (..)
    , LaunchError (..)
    , NetworkChoice (..)
    , parseInvocation
    )
import Interface.Maintenance (runMaintenance)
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
        OpenTui launch -> openTui peer launch
        other -> runMaintenance osKeyStore peer other >>= exitWith


openTui :: UUID -> Launch -> IO ()
openTui peer launch = do
    feed <- case launchNetwork launch of
        NetworkOff -> pure (NetworkFeed Live \_ _ -> pure ())
        NetworkDemo -> pure (NetworkFeed Demo \heard _ -> runNetworkDemo heard)
        NetworkLive listen dial -> do
            listenAt <- address listen
            dialAt <- traverse address dial
            pure (NetworkFeed Live (live peer (launchBook launch) listenAt dialAt))
    runTui feed osKeyStore peer (launchBook launch)


address :: Text -> IO Address
address t = maybe (failLaunch (BadAddress t)) pure (parseAddress t)


-- | hushway を監督しながら、この端末の Manifest の更新を 2 秒ごとに告知する（画面を閉じると止まる）。
live
    :: UUID -> FilePath -> Address -> [Address] -> (Telemetry -> IO ()) -> (EngineStop -> IO ()) -> IO ()
live peer book listen dial heard lost = do
    exe <- hushwayPath
    withEngine
        (EngineConfig exe peer listen dial unregistered)
        (EngineEvents heard lost)
        (watchBook osKeyStore 2000000 book peer)


-- | 環境変数 @OWL_HUSHWAY@、なければ owl と同じフォルダの hushway。
hushwayPath :: IO FilePath
hushwayPath =
    lookupEnv "OWL_HUSHWAY" >>= \case
        Just path -> pure path
        Nothing -> (`replaceFileName` ("hushway" <.> exeExtension)) <$> getExecutablePath
