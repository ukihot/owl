{- | 起動の引数：@owl [--offline | --network-demo] [--listen ADDR] [--dial ADDR]… [帳簿のフォルダ]@。

通信の選択は値として返すだけで、hushway の起動は起動する側（@app/Main.hs@）が基盤層に任せる。
-}
module Owl.Interface.Cli
    ( Launch (..)
    , NetworkChoice (..)
    , LaunchError (..)
    , parseLaunch
    )
where

import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)

import Data.Text qualified as T


data Launch = Launch
    { launchBook :: FilePath
    , launchNetwork :: NetworkChoice
    }
    deriving stock (Eq, Show)


data NetworkChoice
    = NetworkOff
    | NetworkDemo
    | -- | 待ち受けるアドレスと、接続する相手のアドレス（まだ読んでいない文字列）
      NetworkLive Text [Text]
    deriving stock (Eq, Show)


data LaunchError
    = UnknownOption String
    | MissingValue String
    | ExtraArgument String
    | ConflictingOptions
    | BadAddress Text
    deriving stock (Eq, Show)


parseLaunch :: [String] -> Either LaunchError Launch
parseLaunch = go (Chosen Nothing False False Nothing [])
    where
        go chosen = \case
            [] -> finish chosen
            "--offline" : rest -> go chosen {offline = True} rest
            "--network-demo" : rest -> go chosen {demo = True} rest
            "--listen" : value : rest -> case listen chosen of
                Nothing -> go chosen {listen = Just (T.pack value)} rest
                Just _ -> Left ConflictingOptions
            "--dial" : value : rest -> go chosen {dial = dial chosen <> [T.pack value]} rest
            [option@"--listen"] -> Left (MissingValue option)
            [option@"--dial"] -> Left (MissingValue option)
            option : _ | "--" `isPrefixOf` option -> Left (UnknownOption option)
            dir : rest -> case book chosen of
                Nothing -> go chosen {book = Just dir} rest
                Just _ -> Left (ExtraArgument dir)
        finish chosen
            | offline chosen && demo chosen = Left ConflictingOptions
            | (offline chosen || demo chosen) && (isJust (listen chosen) || not (null (dial chosen))) =
                Left ConflictingOptions
            | otherwise = Right (Launch (fromMaybe "." (book chosen)) network)
            where
                network
                    | offline chosen = NetworkOff
                    | demo chosen = NetworkDemo
                    | otherwise = NetworkLive (fromMaybe defaultListen (listen chosen)) (dial chosen)


-- | 同じ LAN の端末から届くよう、すべてのアドレスで待ち受ける（設計書 9.10.1）。
defaultListen :: Text
defaultListen = "0.0.0.0:4433"


data Chosen = Chosen
    { book :: Maybe FilePath
    , offline :: Bool
    , demo :: Bool
    , listen :: Maybe Text
    , dial :: [Text]
    }
