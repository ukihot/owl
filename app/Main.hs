{- | 起動の組み立て（composition root）：引数を読み、通信の表示に何を流すかを決めて画面を開く。

hushway の起動・監督は基盤層（'Owl.Infrastructure.Engine'）が担い、画面は届いた出来事を表示するだけ。
Organization・Membership（Phase 6・8）までは、どの端末にも証明を出さない（'unregistered'）。
-}
module Main (main) where

import Data.Text (Text)
import System.Directory (exeExtension)
import System.Environment (getArgs, getExecutablePath, lookupEnv)
import System.FilePath (replaceFileName, (<.>))

import Owl.Infrastructure.Device (deviceFile, loadPeerId)
import Owl.Infrastructure.Engine
    ( EngineConfig (..)
    , EngineEvents (..)
    , unregistered
    , watchBook
    , withEngine
    )
import Owl.Infrastructure.Ipc.Message (Address, parseAddress)
import Owl.Infrastructure.NetworkDemo (runNetworkDemo)
import Owl.Interface.Cli (Launch (..), LaunchError (..), NetworkChoice (..), parseLaunch)
import Owl.Interface.Presenter.Network.Pulse (Source (..))
import Owl.Interface.Tui (NetworkFeed (..), failLaunch, runTui)
import Owl.Query.NetworkPulse (EngineStop (..), Telemetry)


main :: IO ()
main = do
    launch <- either failLaunch pure . parseLaunch =<< getArgs
    feed <- case launchNetwork launch of
        NetworkOff -> pure (NetworkFeed Live \_ _ -> pure ())
        NetworkDemo -> pure (NetworkFeed Demo \heard _ -> runNetworkDemo heard)
        NetworkLive listen dial -> do
            listenAt <- address listen
            dialAt <- traverse address dial
            pure (NetworkFeed Live (live (launchBook launch) listenAt dialAt))
    runTui feed (launchBook launch)


address :: Text -> IO Address
address t = maybe (failLaunch (BadAddress t)) pure (parseAddress t)


-- | 端末の Peer ID を読み、hushway を監督しながら帳簿の更新を 2 秒ごとに告知する（画面を閉じると止まる）。
live :: FilePath -> Address -> [Address] -> (Telemetry -> IO ()) -> (EngineStop -> IO ()) -> IO ()
live book listen dial heard lost = do
    exe <- hushwayPath
    deviceFile >>= loadPeerId >>= \case
        Left _ -> lost PeerIdUnreadable
        Right peer ->
            withEngine
                (EngineConfig exe peer listen dial unregistered)
                (EngineEvents heard lost)
                (watchBook 2000000 book)


-- | 環境変数 @OWL_HUSHWAY@、なければ owl と同じフォルダの hushway。
hushwayPath :: IO FilePath
hushwayPath =
    lookupEnv "OWL_HUSHWAY" >>= \case
        Just path -> pure path
        Nothing -> (`replaceFileName` ("hushway" <.> exeExtension)) <$> getExecutablePath
