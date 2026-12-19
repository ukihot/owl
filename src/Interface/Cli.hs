{- | 起動の引数（設計書 11.2・11.7.1）。

* @owl [--offline | --network-demo] [--listen ADDR] [--dial ADDR]… [帳簿のフォルダ]@：画面を開く
* @owl check [--book DIR]@：正本を読み込み、照合の結果を示す（9.4.2・9.6）
* @owl unlock --force [--book DIR]@：中断で残った書込のロックを解除する（9.5.3）
* @owl backup DEST [--book DIR] [--with-originals]@：バックアップ（9.14）
* @owl backup verify PATH@：バックアップの照合（鍵は要らない）
* @owl restore BACKUP DIR@：空のフォルダへの復元と検証

* @owl serve [--listen ADDR] [--dial ADDR]… [--book DIR]@：同期のプロセスとして、止めるまで動く（9.9.1）
* @owl peer invite [--listen ADDR] [--address ADDR] [--role owner|bookkeeper|viewer] [--book DIR]@：端末の招待（6.22.4）
* @owl peer join コード [--book DIR]@：招待コードで参加する（帳簿の複製があること）
* @owl peer list|show [端末] [--book DIR]@：構成員の表示
* @owl peer role 端末 役割 [--book DIR]@：役割の変更
* @owl peer revoke 端末 --reason 理由 [--book DIR]@：端末の失効と鍵の更新
* @owl sync start [同じ引数] | stop [--book DIR] | status [--book DIR]@：同期のプロセスの起動・停止・確認
* @owl sync conflicts [--book DIR]@：分岐の競合の確認（9.11.7）
* @owl sync resolve --keep 系列 --reason 理由 [--book DIR]@：残す系列を選んで競合を解決する
* @owl sync quarantine [--discard ID [--force]] [--book DIR]@：隔離中のデータの確認と破棄（9.11.6）
* @owl evidence fetch ID [--from 端末] [--dial ADDR]… [--disk DIR] [--book DIR]@：原本の明示的な取得（9.11.8）
* @owl explore TEXT [--limit N] [--book DIR]@：探索検索（近似。要件定義 8.31）。既定の件数は 10
* @owl trace ID [--up | --down] [--book DIR]@：由来と訂正の連鎖（設計書 6.13、FR-TRC-011）
* @owl graph ID [--depth N] [--limit N] [--up | --down] [--as-of DATE | --at TX] [--book DIR]@：会計グラフ（FR-GRP-*）
* @owl explain ID | balance ACCOUNT [--as-of DATE] | figure REPORT FIGURE-KEY [--book DIR]@：根拠付きの説明（FR-TRC-013・014・020）
* @owl export journal [--format csv|json] | report [REPORT] [--format csv|json|text] | trace [ID] [--format json] | all [--format json] | inspection [--format json|text] | hledger [--format hledger] | advisor [書類] [--format csv|json|text] [--out NEW_FILE] [--period YYYY-MM | --from DATE --to DATE] [--at TX] [--account ACCOUNT] [--counterparty CP] [--book DIR]@：外部形式への出力（設計書 10.4・6.19.6・6.20.8、FR-EXP-*・FR-INS-005・FR-INT-001・FR-RUL-007）。inspection・hledger・advisor は科目・取引先で絞れない。advisor の書類は blue-return・income-expense・consumption-tax・corporate-statements・account-breakdown・business-overview（省略時は課税期間の属性から決める）。--out がなければ標準出力

通信の選択は値として返すだけで、hushway の起動は起動する側（@app/Main.hs@）が基盤層に任せる。
-}
module Interface.Cli
    ( Invocation (..)
    , OriginalAction (..)
    , PeerAction (..)
    , ActorAction (..)
    , SecretText (..)
    , Service (..)
    , serviceOptions
    , Launch (..)
    , NetworkChoice (..)
    , LaunchError (..)
    , Command (..)
    , TraceAction (..)
    , ExportKindInput (..)
    , ExportAction (..)
    , ExplainTarget (..)
    , AsOfInput (..)
    , parseInvocation
    , defaultExploreLimit
    , parseLaunch
    )
where

import Control.Monad (guard)
import Data.Char (isSpace)
import Data.List (isPrefixOf, partition)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Domain.Actor.Registry (ActorRole)
import Domain.Membership (MemberRole (..))
import Query.EvidenceSearch (Search (..))
import Query.Export (ExportFormat (..), parseAdvisorDocument)
import Query.Traceability (Direction (..))

import Domain.Actor.Registry qualified as ActorRegistry
import Domain.Storage qualified as S


data Invocation
    = OpenTui Launch
    | Originals FilePath (Maybe FilePath) OriginalAction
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
    | -- | 同期のプロセスの本体
      ServeBook Service
    | StartSync Service
    | StopSync FilePath
    | ShowSync FilePath
    | SyncConflicts FilePath
    | -- | 帳簿・残す系列の末端・解決の理由
      ResolveSync FilePath Text Text
    | -- | 帳簿・捨てる Quarantine の ID・Equivocation の証拠も捨てるか
      SyncQuarantine FilePath (Maybe Text) Bool
    | -- | 帳簿・保存先・証憑・取得先の端末・接続する相手
      FetchEvidence FilePath (Maybe FilePath) Text (Maybe Text) [Text]
    | -- | 帳簿・探す言葉・候補の件数の上限（範囲は探索検索のクエリが確かめる）
      ExploreBook FilePath Text Int
    | -- | 帳簿・端末の操作
      Peers FilePath PeerAction
    | -- | 帳簿・利用者の操作
      Actors FilePath ActorAction
    | -- | 帳簿・利用者（省略時は既定の利用者）
      SignInBook FilePath (Maybe Text)
    | SignOutBook FilePath
    | WhoAmIBook FilePath
    | -- | 帳簿・説明系の照会（trace・graph・explain）
      ExplainBook FilePath TraceAction
    | -- | 帳簿・出力の指定（owl export、設計書 10.4）
      ExportBook FilePath ExportAction
    deriving stock (Eq, Show)


-- | 招待コード。中身を表示しない（設計書 11.5）。
newtype SecretText = SecretText {secretText :: Text}
    deriving stock Eq


instance Show SecretText where
    show _ = "<招待コード>"


data PeerAction
    = -- | 待ち受けるアドレス・コードに書くアドレス・役割
      InvitePeerAction (Maybe Text) (Maybe Text) MemberRole
    | JoinPeerAction SecretText
    | ListPeersAction
    | ShowPeerAction (Maybe Text)
    | ChangePeerRoleAction Text MemberRole
    | -- | 端末・失効の理由
      RevokePeerAction Text Text
    deriving stock (Eq, Show)


-- | 利用者と本人確認の操作（設計書 6.25.7）。
data ActorAction
    = -- | 表示名・パスキーを登録するか・ラベル・承認を必須にするか
      SetupActorAction Text Bool (Maybe Text) Bool
    | -- | 新しい利用者の表示名と役割
      InviteActorAction Text ActorRole
    | -- | 既存の利用者へのパスキー追加の招待
      InvitePasskeyAction Text
    | JoinActorAction SecretText (Maybe Text)
    | ListActorsAction
    | ShowActorAction (Maybe Text)
    | ChangeActorRoleAction Text ActorRole
    | -- | 利用者・引退の理由
      RetireActorAction Text Text
    | -- | 利用者・パスキーのラベル・停止の理由
      RevokePasskeyAction Text Text Text
    | -- | 承認を必須にするか
      ActorPolicyAction Bool
    deriving stock (Eq, Show)


-- | 説明系の照会（設計書 11.2 の trace・graph・explain）。識別子はまだ解決していない文字列。
data TraceAction
    = TraceAction Text Direction
    | -- | 起点・深さ・ノードごとの上限・方向・時点
      GraphAction Text Int Int Direction AsOfInput
    | ExplainAction ExplainTarget
    deriving stock (Eq, Show)


data ExplainTarget
    = ExplainEntity Text
    | -- | 科目（コード・名称・AC-…）と会計日時点
      ExplainBalance Text (Maybe Day)
    | -- | 確定報告と表示行キー
      ExplainFigure Text Text
    deriving stock (Eq, Show)


data AsOfInput = AsOfCurrent | AsOfDayInput Day | AsOfTxInput Text
    deriving stock (Eq, Show)


-- | 出力の種類（設計書 10.4）。対象は report の報告 ID と trace の起点で、未解決の文字列。
data ExportKindInput
    = ExportJournal
    | ExportReport
    | ExportTrace
    | ExportAll
    | ExportInspection
    | ExportHledger
    | ExportAdvisor
    deriving stock (Eq, Show)


data ExportAction = ExportAction {
    exportKind :: ExportKindInput
    , exportTarget :: Maybe Text
    , exportFormat :: ExportFormat
    , exportOut :: Maybe FilePath
    , exportPeriod :: Maybe Text
    , exportFrom :: Maybe Day
    , exportTo :: Maybe Day
    , exportAt :: Maybe Text
    , exportAccount :: Maybe Text
    , exportCounterparty :: Maybe Text
    }
    deriving stock (Eq, Show)


-- | 使い方を示すサブコマンド。
data Command
    = Check
    | Unlock
    | Backup
    | Restore
    | Init
    | Migrate
    | Recover
    | RotateKeys
    | Evidence
    | Storage
    | Compliance
    | Cache
    | Serve
    | Sync
    | Explore
    | Peer
    | Actor
    | SignIn
    | Trace
    | Graph
    | Explain
    | Export
    deriving stock (Bounded, Enum, Eq, Show)


data OriginalAction
    = AddElectronic FilePath Day Integer Text
    | SearchElectronic Search
    | VerifyElectronic (Maybe Text) (Maybe Text)
    | AddStorage S.ProviderType FilePath
    | -- | NAS（NFS か・サーバー・共有名・マウント先）
      AddNas Bool Text Text FilePath
    | -- | S3 互換（エンドポイント・リージョン・バケット・prefix）
      AddS3 Text Text Text Text
    | -- | 原本を保存先へ暗号化して置く（証憑・保存先）
      PutStorage (Maybe Text) (Maybe Text)
    | -- | 保存先を走査する（保存先・明示的な再走査か）
      ScanStorageAction (Maybe Text) Bool
    | ListStorage
    | RebuildIndex
    | ExportElectronic Day Day FilePath
    deriving stock (Eq, Show)


originalCommand :: Command -> [String] -> Either LaunchError Invocation
originalCommand cmd args = maybe (Left (CommandUsage cmd)) Right do
    (keys, make, rest) <- case (cmd, args) of
        (Evidence, "add" : file : options)
            | not ("--" `isPrefixOf` file) ->
                Just (["--disk", "--date", "--amount", "--counterparty", "--electronic"], add file, options)
        (Evidence, "search" : options) ->
            Just (["--date", "--from", "--to", "--amount", "--min", "--max", "--counterparty"], search, options)
        (Storage, "verify" : options) -> Just (["--disk", "--evidence", "--storage"], verify, options)
        (Storage, "add" : "nas" : dir : options)
            | not ("--" `isPrefixOf` dir) ->
                Just (["--server", "--share", "--protocol"], addNas dir, options)
        (Storage, "add" : "s3" : options) ->
            Just (["--endpoint", "--bucket", "--region", "--prefix"], addS3, options)
        (Storage, "add" : kind : dir : options) | not ("--" `isPrefixOf` dir) -> do
            storage <- lookup kind [("local", S.LocalFilesystem), ("external", S.ExternalDisk)]
            Just ([], const (Just (AddStorage storage dir)), options)
        (Storage, "put" : options) ->
            Just (["--disk", "--evidence", "--storage"], putStorage, options)
        (Storage, "scan" : options) ->
            Just (["--disk", "--storage", "--force"], scanStorage, options)
        (Storage, "list" : options) -> Just ([], const (Just ListStorage), options)
        (Compliance, "export" : options) -> Just (["--disk", "--from", "--to", "--out"], export, options)
        (Cache, "rebuild" : options) -> Just ([], const (Just RebuildIndex), options)
        _ -> Nothing
    options <- pairs ("--book" : keys) rest
    Originals (fromMaybe "." (lookup "--book" options)) (lookup "--disk" options) <$> make options
    where
        pairs _ [] = Just []
        pairs allowed (k : xs) = do
            guard (k `elem` allowed)
            (value, rest) <- case (k, xs) of
                ("--electronic", _) -> Just ("yes", xs)
                ("--force", _) -> Just ("yes", xs)
                (_, v : vs) | not ("--" `isPrefixOf` v), not (null v) -> Just (v, vs)
                _ -> Nothing
            ((k, value) :) <$> pairs (filter (/= k) allowed) rest
        add file opts = do
            guard (isJust (lookup "--electronic" opts))
            name <- T.strip . T.pack <$> lookup "--counterparty" opts
            guard (not (T.null name))
            AddElectronic file
                <$> (lookup "--date" opts >>= readMaybe)
                <*> (lookup "--amount" opts >>= readMaybe)
                <*> pure name
        verify opts =
            Just (VerifyElectronic (T.pack <$> lookup "--evidence" opts) (T.pack <$> lookup "--storage" opts))
        addNas dir opts = do
            server <- T.pack <$> lookup "--server" opts
            share <- T.pack <$> lookup "--share" opts
            protocol <- case lookup "--protocol" opts of
                Nothing -> Just False
                Just "smb" -> Just False
                Just "nfs" -> Just True
                Just _ -> Nothing
            pure (AddNas protocol server share dir)
        addS3 opts = do
            endpoint <- T.pack <$> lookup "--endpoint" opts
            bucket <- T.pack <$> lookup "--bucket" opts
            pure
                ( AddS3
                    endpoint
                    (maybe "us-east-1" T.pack (lookup "--region" opts))
                    bucket
                    (maybe "" T.pack (lookup "--prefix" opts))
                )
        putStorage opts =
            Just (PutStorage (T.pack <$> lookup "--evidence" opts) (T.pack <$> lookup "--storage" opts))
        scanStorage opts =
            Just
                ( ScanStorageAction
                    (T.pack <$> lookup "--storage" opts)
                    (isJust (lookup "--force" opts))
                )
        export opts = do
            start <- lookup "--from" opts >>= readMaybe
            end <- lookup "--to" opts >>= readMaybe
            guard (start <= end)
            ExportElectronic start end <$> lookup "--out" opts
        search opts = do
            (start, end) <- bounds "--date" "--from" "--to" opts
            (low, high) <- bounds "--amount" "--min" "--max" opts
            pure (SearchElectronic (Search start end low high (T.pack <$> lookup "--counterparty" opts)))
        bounds
            :: (Ord a, Read a) => String -> String -> String -> [(String, String)] -> Maybe (Maybe a, Maybe a)
        bounds exact lower upper opts = do
            value <- traverse readMaybe (lookup exact opts)
            lo <- traverse readMaybe (lookup lower opts)
            hi <- traverse readMaybe (lookup upper opts)
            guard (all (\x -> all (x <=) hi) lo)
            case value of
                Nothing -> pure (lo, hi)
                Just _ -> (value, value) <$ guard (isNothing lo && isNothing hi)


-- | 同期のプロセスの帳簿・待ち受けるアドレス・接続する相手（まだ読んでいない文字列）。
data Service = Service {
    serviceBook :: FilePath
    , serviceListen :: Text
    , serviceDial :: [Text]
    }
    deriving stock (Eq, Show)


-- | 帳簿のほかの引数。起動するプロセスに渡す（'parseInvocation' で読み戻せる）。
serviceOptions :: Service -> [String]
serviceOptions service =
    ["--listen", T.unpack (serviceListen service)]
        <> concat [["--dial", T.unpack peer] | peer <- serviceDial service]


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
    = UnknownCommand String
    | UnknownOption String
    | MissingValue String
    | ExtraArgument String
    | ConflictingOptions
    | BadAddress Text
    | -- | サブコマンドの引数が足りない・多すぎる・組み合わせられない
      CommandUsage Command
    deriving stock (Eq, Show)


parseInvocation :: [String] -> Either LaunchError Invocation
parseInvocation = \case
    "evidence" : "fetch" : args -> fetchCommand args
    "evidence" : args -> originalCommand Evidence args
    "storage" : args -> originalCommand Storage args
    "compliance" : args -> originalCommand Compliance args
    "cache" : args -> originalCommand Cache args
    "init" : dir : rest | not ("--" `isPrefixOf` dir) -> InitBook dir <$> initOptions rest
    "init" : _ -> Left (CommandUsage Init)
    "migrate" : "--to" : "2" : rest -> case partition (== "--dry-run") rest of
        (dry, flags) | length dry <= 1 -> flip MigrateBook (not (null dry)) <$> bookOnly Migrate flags
        _ -> Left (CommandUsage Migrate)
    "migrate" : _ -> Left (CommandUsage Migrate)
    "peer" : "recover" : rest -> RecoverBook <$> bookOnly Recover rest
    "peer" : "rotate-keys" : rest -> RotateKeysBook <$> bookOnly RotateKeys rest
    "peer" : rest -> peerCommand rest
    "actor" : rest -> actorCommand rest
    "signin" : rest -> signInCommand rest
    "signout" : rest -> SignOutBook <$> bookOnly SignIn rest
    "whoami" : rest -> WhoAmIBook <$> bookOnly SignIn rest
    "check" : rest -> CheckBook <$> bookOnly Check rest
    "unlock" : rest -> case partition (== "--force") rest of
        ([_], others) -> UnlockBook <$> bookOnly Unlock others
        _ -> Left (CommandUsage Unlock)
    ["backup", "verify", path] -> Right (VerifyBackup path)
    "backup" : rest -> backup Nothing Nothing False rest
    ["restore", from, to] -> Right (RestoreBook from to)
    "restore" : _ -> Left (CommandUsage Restore)
    "serve" : rest -> ServeBook <$> service Serve rest
    "sync" : "start" : rest -> StartSync <$> service Sync rest
    "sync" : "stop" : rest -> StopSync <$> bookOnly Sync rest
    "sync" : "status" : rest -> ShowSync <$> bookOnly Sync rest
    "sync" : "conflicts" : rest -> SyncConflicts <$> bookOnly Sync rest
    "sync" : "resolve" : rest -> syncResolve rest
    "sync" : "quarantine" : rest -> syncQuarantine rest
    "sync" : _ -> Left (CommandUsage Sync)
    "explore" : rest -> explore Nothing Nothing Nothing rest
    "trace" : rest -> traceCommand rest
    "graph" : rest -> graphCommand rest
    "explain" : rest -> explainCommand rest
    "export" : rest -> exportCommand rest
    args -> OpenTui <$> parseLaunch args
    where
        service command args = maybe (Left (CommandUsage command)) Right do
            options <- valued args
            let
                given name = [v | (k, v) <- options, k == name]
            guard (length (given "--book") <= 1 && length (given "--listen") <= 1)
            pure
                ( Service
                    (fromMaybe "." (lookup "--book" options))
                    (maybe defaultListen T.pack (lookup "--listen" options))
                    (map T.pack (given "--dial"))
                )
        valued = \case
            [] -> Just []
            option : value : rest
                | option `elem` ["--book", "--listen", "--dial"]
                , not ("--" `isPrefixOf` value) ->
                    ((option, value) :) <$> valued rest
            _ -> Nothing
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
        peerCommand args = maybe (Left (CommandUsage Peer)) Right do
            (positional, options) <- peerArgs args
            let
                book = fromMaybe "." (lookup "--book" options)
                roleOf word = lookup word [("owner", Owner), ("bookkeeper", Bookkeeper), ("viewer", Viewer)]
            case positional of
                ["invite"] -> do
                    guard (all (`elem` ["--book", "--listen", "--address", "--role"]) (map fst options))
                    role <- maybe (Just Bookkeeper) roleOf (lookup "--role" options)
                    pure
                        ( Peers
                            book
                            ( InvitePeerAction
                                (T.pack <$> lookup "--listen" options)
                                (T.pack <$> lookup "--address" options)
                                role
                            )
                        )
                ["join", code] -> do
                    guard (all (== "--book") (map fst options))
                    pure (Peers book (JoinPeerAction (SecretText (T.pack code))))
                ["list"] -> do
                    guard (all (== "--book") (map fst options))
                    pure (Peers book ListPeersAction)
                ["show"] -> do
                    guard (all (== "--book") (map fst options))
                    pure (Peers book (ShowPeerAction Nothing))
                ["show", peer] -> do
                    guard (all (== "--book") (map fst options))
                    pure (Peers book (ShowPeerAction (Just (T.pack peer))))
                ["role", peer, word] -> do
                    guard (all (== "--book") (map fst options))
                    role <- roleOf word
                    pure (Peers book (ChangePeerRoleAction (T.pack peer) role))
                ["revoke", peer] -> do
                    guard (all (`elem` ["--book", "--reason"]) (map fst options))
                    reason <- lookup "--reason" options
                    guard (not (null reason))
                    pure (Peers book (RevokePeerAction (T.pack peer) (T.pack reason)))
                _ -> Nothing
        signInCommand args = maybe (Left (CommandUsage SignIn)) Right do
            (positional, options) <- actorArgs args
            guard (all (== "--book") (map fst options))
            case positional of
                [] -> pure (SignInBook (bookOf options) Nothing)
                [actor] -> pure (SignInBook (bookOf options) (Just (T.pack actor)))
                _ -> Nothing
        actorCommand args = maybe (Left (CommandUsage Actor)) Right do
            (positional, options, flags) <- actorArgsFull args
            let
                book = bookOf options
                only allowed = all (`elem` allowed) (map fst options)
                actorRoleOf word = lookup word [("owner", ActorRegistry.Owner), ("member", ActorRegistry.Member)]
            case positional of
                ["setup", name] -> do
                    guard (only ["--book", "--label"])
                    guard (all (`elem` ["--passkey", "--require-approval"]) flags)
                    pure
                        ( Actors
                            book
                            ( SetupActorAction
                                (T.pack name)
                                ("--passkey" `elem` flags)
                                (T.pack <$> lookup "--label" options)
                                ("--require-approval" `elem` flags)
                            )
                        )
                ["invite", name] -> do
                    guard (only ["--book", "--role"])
                    guard (null flags)
                    role <- maybe (Just ActorRegistry.Member) actorRoleOf (lookup "--role" options)
                    pure (Actors book (InviteActorAction (T.pack name) role))
                ["invite"] -> do
                    guard (only ["--book", "--passkey-for"])
                    guard (null flags)
                    target <- lookup "--passkey-for" options
                    pure (Actors book (InvitePasskeyAction (T.pack target)))
                ["join", code] -> do
                    guard (only ["--book", "--label"])
                    guard (null flags)
                    pure
                        ( Actors
                            book
                            ( JoinActorAction
                                (SecretText (T.pack code))
                                (T.pack <$> lookup "--label" options)
                            )
                        )
                ["list"] -> do
                    guard (only ["--book"] && null flags)
                    pure (Actors book ListActorsAction)
                ["show"] -> do
                    guard (only ["--book"] && null flags)
                    pure (Actors book (ShowActorAction Nothing))
                ["show", actor] -> do
                    guard (only ["--book"] && null flags)
                    pure (Actors book (ShowActorAction (Just (T.pack actor))))
                ["role", actor, word] -> do
                    guard (only ["--book"] && null flags)
                    role <- actorRoleOf word
                    pure (Actors book (ChangeActorRoleAction (T.pack actor) role))
                ["retire", actor] -> do
                    guard (only ["--book", "--reason"] && null flags)
                    reason <- lookup "--reason" options
                    guard (any (not . isSpace) reason)
                    pure (Actors book (RetireActorAction (T.pack actor) (T.pack reason)))
                ["passkey", "revoke", actor, label] -> do
                    guard (only ["--book", "--reason"] && null flags)
                    reason <- lookup "--reason" options
                    guard (any (not . isSpace) reason)
                    pure
                        ( Actors
                            book
                            (RevokePasskeyAction (T.pack actor) (T.pack label) (T.pack reason))
                        )
                ["policy", "require"] -> do
                    guard (only ["--book"] && null flags)
                    pure (Actors book (ActorPolicyAction True))
                ["policy", "optional"] -> do
                    guard (only ["--book"] && null flags)
                    pure (Actors book (ActorPolicyAction False))
                _ -> Nothing
        actorArgs args = do
            (positional, options, flags) <- actorArgsFull args
            guard (null flags)
            pure (positional, options)
        actorArgsFull = go [] [] []
            where
                go positional options flags = \case
                    [] -> Just (reverse positional, reverse options, reverse flags)
                    flag : rest
                        | flag `elem` ["--passkey", "--require-approval"]
                        , flag `notElem` flags ->
                            go positional options (flag : flags) rest
                    option : value : rest
                        | option
                            `elem` ["--book", "--role", "--reason", "--label", "--passkey-for"]
                        , not ("--" `isPrefixOf` value)
                        , not (null value)
                        , option `notElem` map fst options ->
                            go positional ((option, value) : options) flags rest
                    value : rest
                        | not ("--" `isPrefixOf` value) ->
                            go (value : positional) options flags rest
                    _ -> Nothing
        peerArgs = go [] []
            where
                go positional options = \case
                    [] -> Just (reverse positional, reverse options)
                    option : value : rest
                        | option `elem` ["--book", "--listen", "--address", "--role", "--reason"]
                        , not ("--" `isPrefixOf` value)
                        , not (null value)
                        , option `notElem` map fst options ->
                            go positional ((option, value) : options) rest
                    value : rest
                        | not ("--" `isPrefixOf` value) -> go (value : positional) options rest
                    _ -> Nothing
        syncResolve args = maybe (Left (CommandUsage Sync)) Right do
            options <- valuedOptions ["--book", "--keep", "--reason"] args
            keep <- lookup "--keep" options
            reason <- lookup "--reason" options
            guard (any (not . isSpace) reason)
            pure (ResolveSync (fromMaybe "." (lookup "--book" options)) (T.pack keep) (T.pack reason))
        syncQuarantine args = maybe (Left (CommandUsage Sync)) Right do
            let
                (forces, rest) = partition (== "--force") args
            guard (length forces <= 1)
            options <- valuedOptions ["--book", "--discard"] rest
            guard (null forces || isJust (lookup "--discard" options))
            pure
                ( SyncQuarantine
                    (fromMaybe "." (lookup "--book" options))
                    (T.pack <$> lookup "--discard" options)
                    (not (null forces))
                )
        fetchCommand args = maybe (Left (CommandUsage Evidence)) Right do
            (evidence, options) <- case args of
                evidence : rest
                    | not ("--" `isPrefixOf` evidence)
                    , not (null evidence) ->
                        (evidence,) <$> fetchOptions rest
                _ -> Nothing
            pure
                ( FetchEvidence
                    (fromMaybe "." (lookup "--book" options))
                    (lookup "--disk" options)
                    (T.pack evidence)
                    (T.pack <$> lookup "--from" options)
                    [T.pack dial | (key, dial) <- options, key == "--dial"]
                )
        fetchOptions = go []
            where
                go acc = \case
                    [] -> Just (reverse acc)
                    option : value : rest
                        | option `elem` ["--book", "--disk", "--from", "--dial"]
                        , not ("--" `isPrefixOf` value)
                        , not (null value)
                        , option == "--dial" || option `notElem` map fst acc ->
                            go ((option, value) : acc) rest
                    _ -> Nothing
        valuedOptions allowed = go []
            where
                go acc = \case
                    [] -> Just (reverse acc)
                    option : value : rest
                        | option `elem` allowed
                        , not ("--" `isPrefixOf` value)
                        , not (null value)
                        , option `notElem` map fst acc ->
                            go ((option, value) : acc) rest
                    _ -> Nothing
        bookOnly command = \case
            [] -> Right "."
            ["--book", dir] -> Right dir
            _ -> Left (CommandUsage command)
        explore book text limit = \case
            [] -> case text of
                Just t -> Right (ExploreBook (fromMaybe "." book) t (fromMaybe defaultExploreLimit limit))
                Nothing -> Left (CommandUsage Explore)
            "--book" : dir : rest | Nothing <- book -> explore (Just dir) text limit rest
            "--limit" : n : rest | Nothing <- limit, Just l <- readMaybe n -> explore book text (Just l) rest
            t : rest | Nothing <- text, not ("--" `isPrefixOf` t) -> explore book (Just (T.pack t)) limit rest
            _ -> Left (CommandUsage Explore)
        traceCommand args = maybe (Left (CommandUsage Trace)) Right do
            (positional, options) <- traceArgs args
            case positional of
                [target] -> do
                    direction <- directionOf options
                    pure (ExplainBook (bookOf options) (TraceAction (T.pack target) direction))
                _ -> Nothing
        graphCommand args = maybe (Left (CommandUsage Graph)) Right do
            (positional, options) <- traceArgs args
            case positional of
                [target] -> do
                    direction <- directionOf options
                    depth <- intOption "--depth" 10 options
                    limit <- intOption "--limit" 50 options
                    asOf <- asOfOf options
                    pure
                        ( ExplainBook
                            (bookOf options)
                            (GraphAction (T.pack target) depth limit direction asOf)
                        )
                _ -> Nothing
        explainCommand args = maybe (Left (CommandUsage Explain)) Right do
            (positional, options) <- traceArgs args
            target <- case positional of
                ["balance", account] -> do
                    day <- traverse readMaybe (lookup "--as-of" options)
                    pure (ExplainBalance (T.pack account) day)
                ["figure", report, key] ->
                    pure (ExplainFigure (T.pack report) (T.pack key))
                [target]
                    | target `notElem` ["balance", "figure"] ->
                        pure (ExplainEntity (T.pack target))
                _ -> Nothing
            pure (ExplainBook (bookOf options) (ExplainAction target))
        bookOf options = fromMaybe "." (lookup "--book" options)
        directionOf options = case (lookup "--up" options, lookup "--down" options) of
            (Just _, Just _) -> Nothing
            (Just _, Nothing) -> Just Upstream
            (Nothing, Just _) -> Just Downstream
            (Nothing, Nothing) -> Just Both
        intOption name fallback options = case lookup name options of
            Nothing -> Just fallback
            Just raw -> readMaybe raw
        asOfOf options = case (lookup "--as-of" options, lookup "--at" options) of
            (Just _, Just _) -> Nothing
            (Just raw, Nothing) -> AsOfDayInput <$> readMaybe raw
            (Nothing, Just tx) -> Just (AsOfTxInput (T.pack tx))
            (Nothing, Nothing) -> Just AsOfCurrent
        traceArgs = go [] []
            where
                go positional options = \case
                    [] -> Just (reverse positional, reverse options)
                    option : rest
                        | option `elem` ["--up", "--down"]
                        , option `notElem` map fst options ->
                            go positional ((option, "") : options) rest
                    option : value : rest
                        | option
                            `elem` ["--book", "--depth", "--limit", "--as-of", "--at"]
                        , not ("--" `isPrefixOf` value)
                        , not (null value)
                        , option `notElem` map fst options ->
                            go positional ((option, value) : options) rest
                    value : rest
                        | not ("--" `isPrefixOf` value) -> go (value : positional) options rest
                    _ -> Nothing
        exportCommand args = maybe (Left (CommandUsage Export)) Right do
            (kind, target, options) <- case args of
                "journal" : rest -> exportArgs ExportJournal False rest
                "report" : rest -> exportArgs ExportReport True rest
                "trace" : rest -> exportArgs ExportTrace True rest
                "all" : rest -> exportArgs ExportAll False rest
                "inspection" : rest -> exportArgs ExportInspection False rest
                "hledger" : rest -> exportArgs ExportHledger False rest
                "advisor" : rest -> exportArgs ExportAdvisor True rest
                _ -> Nothing
            format <- case lookup "--format" options of
                Nothing -> Just (defaultFormat kind)
                Just raw ->
                    lookup
                        raw
                        [("csv", ExportCsv), ("json", ExportJson), ("text", ExportText), ("hledger", ExportHledgerFormat)]
            guard (formatAllowed kind format)
            period <- traverse validPeriod (lookup "--period" options)
            from <- traverse readMaybe (lookup "--from" options)
            to <- traverse readMaybe (lookup "--to" options)
            guard (isNothing period || (isNothing from && isNothing to))
            guard (all (\start -> all (start <=) to) from)
            guard (kind /= ExportReport || isNothing (lookup "--counterparty" options))
            guard (kind /= ExportTrace || isNothing (lookup "--account" options))
            guard (kind /= ExportTrace || isNothing (lookup "--counterparty" options))
            guard
                ( kind `notElem` [ExportInspection, ExportHledger, ExportAdvisor]
                    || isNothing (lookup "--account" options)
                )
            guard
                ( kind `notElem` [ExportInspection, ExportHledger, ExportAdvisor]
                    || isNothing (lookup "--counterparty" options)
                )
            guard (kind /= ExportAdvisor || all (isJust . parseAdvisorDocument . T.pack) target)
            pure
                ( ExportBook
                    (fromMaybe "." (lookup "--book" options))
                    ExportAction {
                        exportKind = kind
                        , exportTarget = T.pack <$> target
                        , exportFormat = format
                        , exportOut = lookup "--out" options
                        , exportPeriod = T.pack <$> period
                        , exportFrom = from
                        , exportTo = to
                        , exportAt = T.pack <$> lookup "--at" options
                        , exportAccount = T.pack <$> lookup "--account" options
                        , exportCounterparty = T.pack <$> lookup "--counterparty" options
                        }
                )
            where
                defaultFormat = \case
                    ExportJournal -> ExportCsv
                    ExportReport -> ExportCsv
                    ExportTrace -> ExportJson
                    ExportAll -> ExportJson
                    ExportInspection -> ExportJson
                    ExportHledger -> ExportHledgerFormat
                    ExportAdvisor -> ExportJson
                formatAllowed kind format = case kind of
                    ExportJournal -> format `elem` [ExportCsv, ExportJson]
                    ExportReport -> format /= ExportHledgerFormat
                    ExportTrace -> format == ExportJson
                    ExportAll -> format == ExportJson
                    ExportInspection -> format `elem` [ExportJson, ExportText]
                    ExportHledger -> format == ExportHledgerFormat
                    ExportAdvisor -> format `elem` [ExportCsv, ExportJson, ExportText]
                validPeriod raw = case raw of
                    [y1, y2, y3, y4, '-', m1, m2]
                        | all isDigitChar [y1, y2, y3, y4, m1, m2]
                        , let
                            month = read [m1, m2] :: Int
                        , 1 <= month && month <= 12 ->
                            Just raw
                    _ -> Nothing
                isDigitChar c = '0' <= c && c <= '9'
                exportArgs kind targetAllowed args' = do
                    (positional, options) <- go [] [] args'
                    target <- case positional of
                        [] -> Just Nothing
                        [one] | targetAllowed -> Just (Just one)
                        _ -> Nothing
                    pure (kind, target, options)
                    where
                        go positional options = \case
                            [] -> Just (reverse positional, reverse options)
                            option : value : rest
                                | option
                                    `elem` [ "--book"
                                           , "--format"
                                           , "--out"
                                           , "--period"
                                           , "--from"
                                           , "--to"
                                           , "--at"
                                           , "--account"
                                           , "--counterparty"
                                           ]
                                , not ("--" `isPrefixOf` value)
                                , not (null value)
                                , option `notElem` map fst options ->
                                    go positional ((option, value) : options) rest
                            value : rest
                                | not ("--" `isPrefixOf` value) ->
                                    go (value : positional) options rest
                            _ -> Nothing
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


-- | 探索検索の候補の件数の既定。
defaultExploreLimit :: Int
defaultExploreLimit = 10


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
