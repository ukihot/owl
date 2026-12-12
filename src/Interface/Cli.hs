{- | 起動の引数（設計書 11.2・11.7.1）。

* @owl [--offline | --network-demo] [--listen ADDR] [--dial ADDR]… [帳簿のフォルダ]@：画面を開く
* @owl check [--book DIR]@：正本を読み込み、照合の結果を示す（9.4.2・9.6）
* @owl unlock --force [--book DIR]@：中断で残った書込のロックを解除する（9.5.3）
* @owl backup DEST [--book DIR] [--with-originals]@：バックアップ（9.14）
* @owl backup verify PATH@：バックアップの照合（鍵は要らない）
* @owl restore BACKUP DIR@：空のフォルダへの復元と検証

通信の選択は値として返すだけで、hushway の起動は起動する側（@app/Main.hs@）が基盤層に任せる。
-}
module Interface.Cli
    ( Invocation (..)
    , Launch (..)
    , NetworkChoice (..)
    , LaunchError (..)
    , Command (..)
    , parseInvocation
    , parseLaunch
    )
where

import Data.List (isPrefixOf, partition)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)

import Data.Text qualified as T


data Invocation
    = OpenTui Launch
    | InitBook FilePath [(String, String)]
    | MigrateBook FilePath Bool
    | RecoverBook FilePath
    | RotateKeysBook FilePath
    | CheckBook FilePath
    | UnlockBook FilePath
    | -- | 帳簿・書き先（この下に @.owlbak@ を作る）・原本を含めるか
      BackupBook FilePath FilePath Bool
    | VerifyBackup FilePath
    | -- | バックアップ・復元先
      RestoreBook FilePath FilePath
    deriving stock (Eq, Show)


-- | 使い方を示すサブコマンド。
data Command = Check | Unlock | Backup | Restore | Init | Migrate | Recover | RotateKeys
    deriving stock (Bounded, Enum, Eq, Show)


data Launch = Launch {
    launchBook :: FilePath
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
    | -- | サブコマンドの引数が足りない・多すぎる・組み合わせられない
      CommandUsage Command
    deriving stock (Eq, Show)


parseInvocation :: [String] -> Either LaunchError Invocation
parseInvocation = \case
    "init" : dir : rest | not ("--" `isPrefixOf` dir) -> InitBook dir <$> initOptions rest
    "init" : _ -> Left (CommandUsage Init)
    "migrate" : "--to" : "2" : rest -> case partition (== "--dry-run") rest of
        (dry, flags) | length dry <= 1 -> flip MigrateBook (not (null dry)) <$> bookOnly Migrate flags
        _ -> Left (CommandUsage Migrate)
    "migrate" : _ -> Left (CommandUsage Migrate)
    "peer" : "recover" : rest -> RecoverBook <$> bookOnly Recover rest
    "peer" : "rotate-keys" : rest -> RotateKeysBook <$> bookOnly RotateKeys rest
    "check" : rest -> CheckBook <$> bookOnly Check rest
    "unlock" : rest -> case partition (== "--force") rest of
        ([_], others) -> UnlockBook <$> bookOnly Unlock others
        _ -> Left (CommandUsage Unlock)
    ["backup", "verify", path] -> Right (VerifyBackup path)
    "backup" : rest -> backup Nothing Nothing False rest
    ["restore", from, to] -> Right (RestoreBook from to)
    "restore" : _ -> Left (CommandUsage Restore)
    args -> OpenTui <$> parseLaunch args
    where
        initOptions [] = Right []
        initOptions (option : value : rest)
            | option
                `elem` [ "--name"
                       , "--entity"
                       , "--fy-start"
                       , "--chart"
                       , "--policy"
                       , "--office-name"
                       , "--office-address"
                       , "--office-opened-on"
                       ]
            , not ("--" `isPrefixOf` value) = do
                more <- initOptions rest
                if option `elem` map fst more then Left (CommandUsage Init) else Right ((option, value) : more)
        initOptions _ = Left (CommandUsage Init)
        bookOnly command = \case
            [] -> Right "."
            ["--book", dir] -> Right dir
            _ -> Left (CommandUsage command)
        backup book dest originals = \case
            [] -> case dest of
                Just d -> Right (BackupBook (fromMaybe "." book) d originals)
                Nothing -> Left (CommandUsage Backup)
            "--book" : dir : rest | Nothing <- book -> backup (Just dir) dest originals rest
            "--with-originals" : rest | not originals -> backup book dest True rest
            d : rest | Nothing <- dest, not ("--" `isPrefixOf` d) -> backup book (Just d) originals rest
            _ -> Left (CommandUsage Backup)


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


data Chosen = Chosen {
    book :: Maybe FilePath
    , offline :: Bool
    , demo :: Bool
    , listen :: Maybe Text
    , dial :: [Text]
    }
