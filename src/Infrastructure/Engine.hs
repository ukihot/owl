{- | hushway の起動と監督（設計書 9.9.3・9.9.4）。

owl が子プロセスとして hushway を起動し、IPC の口とセッショントークンで互いを確かめてから、
待受・接続を指示し、Peer の認証の署名と検証を受け持つ。hushway には秘密鍵・平文を渡さない。

* 起動：口を作る → hushway を起動し、標準入力でトークンを渡す → 接続した相手の PID を確かめる →
  @Hello@ の版とトークン（定数時間の比較）を確かめる → @Start@・@Connect@ を送る。
* 認証：@AuthChallenge@ に 'Authenticator' の証明を返す（出せなければ辞退する）。
  @PeerProof@ はその接続の Challenge と合わせて検証し、結果を返す。Exporter の値は接続が閉じるまでしか持たない。
* 停止：理由（'EngineStop'）を知らせる。止まった・確認に失敗した場合だけ、回数と間隔を限って起動し直す。
  hushway が止まっても記帳は止めない。

ponytail: Haskell の 'ByteString' は消去できないので、トークン・Exporter の値はメモリに残りうる。
crypton の ScrubbedBytes は鍵管理（Phase 6）と合わせて入れる。
-}
module Infrastructure.Engine
    ( Authenticator (..)
    , unregistered
    , EngineConfig (..)
    , EngineEvents (..)
    , Engine
    , withEngine
    , announce
    , watchBook
    , checkHello
    , restartAfter
    )
where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar
    ( MVar
    , modifyMVar_
    , newEmptyMVar
    , newMVar
    , putMVar
    , readMVar
    , takeMVar
    )
import Control.Exception (IOException, bracket, finally, try)
import Data.Bits (xor, (.|.))
import Data.ByteString (ByteString)
import Data.Char (intToDigit)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Entropy (getEntropy)
import System.IO (hClose, hPutStr)
import System.Process
    ( CreateProcess (..)
    , ProcessHandle
    , StdStream (..)
    , createProcess
    , getPid
    , getProcessExitCode
    , proc
    , terminateProcess
    , waitForProcess
    )

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Ipc.Message
import Infrastructure.Ipc.Pipe
import Infrastructure.Store.Manifest (manifestAnnouncement)
import Query.NetworkPulse (ConnRole, EngineStop (..), Telemetry (..))


-- | Peer の認証の署名と検証（設計書 9.9.4）。鍵は owl の中にだけある。
data Authenticator = Authenticator
    { authProve :: Exporter -> ConnRole -> UUID -> IO (Maybe ByteString)
    -- ^ 自分の証明（Exporter・自分の役割・相手が名乗る Peer ID に署名する）。出せなければ 'Nothing'
    , authVerify :: Exporter -> ConnRole -> UUID -> ByteString -> IO Bool
    -- ^ 相手の証明を検証する
    }


{- | Organization・Membership にまだ登録していない端末。証明を出さず（辞退する）、相手の証明も受け入れない。
鍵管理と Membership（Phase 6・8）までの本番の振る舞いで、正しくない相手を認証済みとして見せない。
-}
unregistered :: Authenticator
unregistered = Authenticator (\_ _ _ -> pure Nothing) (\_ _ _ _ -> pure False)


data EngineConfig = EngineConfig
    { engineExecutable :: FilePath
    , enginePeer :: UUID
    , engineListen :: Address
    , engineDial :: [Address]
    , engineAuthenticator :: Authenticator
    }


data EngineEvents = EngineEvents
    { onTelemetry :: Telemetry -> IO ()
    , onStopped :: EngineStop -> IO ()
    }


-- | 動いている hushway（起動し直したら次の hushway）への指示の口と、最後に告知した帳簿の要約。
data Engine = Engine
    { engineCurrent :: MVar (Maybe Pipes)
    , engineLatest :: MVar (Maybe (Word64, ByteString))
    }


-- | hushway を監督しながら @body@ を行う。@body@ が終われば hushway を止める。
withEngine :: EngineConfig -> EngineEvents -> (Engine -> IO a) -> IO a
withEngine config events body = do
    engine <- Engine <$> newMVar Nothing <*> newMVar Nothing
    bracket (forkIO (supervise config events engine)) killThread \_ -> body engine


{- | 自端末の帳簿の更新を告知する。hushway が動いていなければ 'False' を返し、
起動した（起動し直した）ときに最後の告知を送る（hushway は告知を覚えていない）。
-}
announce :: Engine -> Word64 -> ByteString -> IO Bool
announce engine n hash = do
    modifyMVar_ (engineLatest engine) (const (pure (Just (n, hash))))
    readMVar (engineCurrent engine) >>= \case
        Nothing -> pure False
        Just pipes -> either (const False) (const True) <$> writeMessage pipes (encodeToEngine (Announce n hash))


{- | 帳簿（@root@）の自端末（@peer@）の Manifest を @interval@ マイクロ秒ごとに確かめ、変わったら番号と要約を告知する（9.9.1）。
読めない間は告知せず、次の確認で読めれば告知する。
ponytail: 定期的な確認だけ。ファイルの変更通知は確認の間隔が問題になれば足す。
-}
watchBook :: KeyStore -> Int -> FilePath -> UUID -> Engine -> IO ()
watchBook keys interval root peer engine = go Nothing
    where
        go announced = do
            digest <- try @IOException (manifestAnnouncement keys root peer)
            next <- case digest of
                Right (Just current@(n, hash))
                    | Just current /= announced -> Just current <$ announce engine n hash
                _ -> pure announced
            threadDelay interval
            go next


-- | hushway の名乗り：版が一致し、トークンが一致する（定数時間で比べる）。
checkHello :: ByteString -> FromEngine -> Bool
checkHello token = \case
    Hello version offered ->
        version == protocolVersion
            && BS.length offered == BS.length token
            && BS.foldl' (.|.) 0 (BS.packZipWith xor offered token) == 0
    _ -> False


{- | 止まった理由と、待受に至らずに続いた起動の回数（待受まで至ったら 0）から、起動し直すまでの待ち（マイクロ秒）。
設定や環境の問題（実行ファイルがない・待受できない）は起動し直しても直らないので 'Nothing'。
-}
restartAfter :: EngineStop -> Int -> Maybe Int
restartAfter stop failures = case stop of
    EngineMissing -> Nothing
    ListenFailed _ -> Nothing
    EngineCrashed -> backoff
    EngineUntrusted -> backoff
    PeerIdUnreadable -> Nothing
    where
        backoff
            | failures < maxFailures = Just (1000000 * 2 ^ failures)
            | otherwise = Nothing
        maxFailures = 3


supervise :: EngineConfig -> EngineEvents -> Engine -> IO ()
supervise config events engine = go 0
    where
        go failures = do
            (stop, listened) <- runOnce config events engine
            onStopped events stop
            let
                failures' = if listened then 0 else failures + 1
            case restartAfter stop failures' of
                Nothing -> pure ()
                Just delay -> threadDelay delay >> go failures'


-- | hushway を一度起動し、止まるまで仲立ちする。止まった理由と、待受まで至ったか。
runOnce :: EngineConfig -> EngineEvents -> Engine -> IO (EngineStop, Bool)
runOnce config events engine = do
    name <- (\supply -> "\\\\.\\pipe\\owl-" <> UUID.toString (supply 0)) <$> newIdSupply
    openPipes name >>= \case
        Left PipeUnsupported -> pure (EngineMissing, False)
        Left _ -> pure (EngineCrashed, False)
        Right pipes -> do
            helpers <- newIORef []
            listened <- newIORef False
            stop <-
                session name pipes helpers listened
                    `finally` (readIORef helpers >>= mapM_ takeMVar >> closePipes pipes)
            (stop,) <$> readIORef listened
    where
        session name pipes helpers listened = do
            token <- getEntropy tokenLength
            spawned <-
                try @IOException $
                    createProcess
                        (proc (engineExecutable config) ["--pipe", name])
                            { std_in = CreatePipe
                            , std_out = NoStream
                            , std_err = NoStream
                            }
            case spawned of
                Left _ -> pure EngineMissing
                Right (Just stdin, _, _, process) ->
                    (`finally` (terminateProcess process >> waitForProcess process)) do
                        sent <- try @IOException (hPutStr stdin (hex token <> "\n") >> hClose stdin)
                        pid <- getPid process
                        case (sent, pid) of
                            (Right (), Just p) ->
                                helper helpers (acceptPipes pipes p (exitedOrTimedOut process)) >>= \case
                                    Left WrongClient -> pure EngineUntrusted
                                    Left _ -> pure EngineCrashed
                                    Right () -> greet token pipes helpers listened
                            _ -> pure EngineCrashed
                Right _ -> pure EngineCrashed
        greet token pipes helpers listened = do
            inbox <- newChan
            done <- newEmptyMVar
            atomicModifyIORef' helpers (\hs -> (done : hs, ()))
            _ <- forkIO (readAll pipes (writeChan inbox) `finally` putMVar done ())
            readChan inbox >>= \case
                Just (Just hello) | checkHello token hello -> do
                    started <-
                        mapM
                            (writeMessage pipes . encodeToEngine)
                            (Start (enginePeer config) (engineListen config) : map Connect (engineDial config))
                    if all (either (const False) (const True)) started
                        then
                            ( do
                                -- 口を公開してから最後の告知を読む（その間の 'announce' はどちらかが送る）
                                modifyMVar_ (engineCurrent engine) (const (pure (Just pipes)))
                                readMVar (engineLatest engine) >>= mapM_ (\(n, hash) -> send pipes (Announce n hash))
                                relay pipes inbox listened Map.empty
                            )
                                `finally` modifyMVar_ (engineCurrent engine) (const (pure Nothing))
                        else pure EngineCrashed
                Just Nothing -> pure EngineUntrusted
                Just (Just _) -> pure EngineUntrusted
                Nothing -> pure EngineCrashed
        relay pipes inbox listened challenges =
            readChan inbox >>= \case
                Nothing -> pure EngineCrashed
                Just Nothing -> pure EngineUntrusted
                Just (Just message) -> case message of
                    StartFailed failure -> pure (ListenFailed failure)
                    Hello _ _ -> pure EngineUntrusted
                    AuthChallenge conn exporter role claimed -> do
                        proof <- authProve (engineAuthenticator config) exporter role claimed
                        send pipes (maybe (AuthDecline conn) (AuthProof conn) (proof >>= limited))
                        relay pipes inbox listened (Map.insert conn (exporter, role, claimed) challenges)
                    PeerProof conn proof -> do
                        accepted <- case Map.lookup conn challenges of
                            Just (exporter, role, claimed) -> authVerify (engineAuthenticator config) exporter role claimed proof
                            Nothing -> pure False
                        send pipes (PeerVerdict conn accepted)
                        relay pipes inbox listened (Map.delete conn challenges)
                    ConnectionClosed conn -> relay pipes inbox listened (Map.delete conn challenges)
                    PeerAuthenticated _ _ -> relay pipes inbox listened challenges
                    -- ponytail: Anti-Entropy（Phase 9）までは告知を表示するだけで、取りに行かない
                    ManifestAnnounced {} -> relay pipes inbox listened challenges
                    EngineTelemetry telemetry -> do
                        case telemetry of
                            Listening _ -> atomicModifyIORef' listened (const (True, ()))
                            _ -> pure ()
                        onTelemetry events telemetry
                        relay pipes inbox listened challenges
        send pipes message = () <$ writeMessage pipes (encodeToEngine message)
        limited proof
            | BS.length proof <= proofLimit = Just proof
            | otherwise = Nothing


{- | 読めたメッセージを順に渡す。'Nothing' は口が閉じた・読めない（ここで終わる）、
@Just Nothing@ は定義に合わないメッセージ（ここで終わる）。
-}
readAll :: Pipes -> (Maybe (Maybe FromEngine) -> IO ()) -> IO ()
readAll pipes deliver =
    readMessage pipes >>= \case
        Right (Just body) -> case decodeFromEngine body of
            Just message -> deliver (Just (Just message)) >> readAll pipes deliver
            Nothing -> deliver (Just Nothing)
        _ -> deliver Nothing


-- | 別のスレッドで行い、結果を待つ（待つ側は止められる）。口を閉じる前に、終わるのを待つ。
helper :: IORef [MVar ()] -> IO a -> IO a
helper helpers action = do
    result <- newEmptyMVar
    done <- newEmptyMVar
    atomicModifyIORef' helpers (\hs -> (done : hs, ()))
    _ <- forkIO ((action >>= putMVar result) `finally` putMVar done ())
    takeMVar result


-- | hushway が接続してくるのを待つのをやめるとき：プロセスが終わったか、上限（10 秒）を過ぎた。
exitedOrTimedOut :: ProcessHandle -> IO ()
exitedOrTimedOut process = go (0 :: Int)
    where
        step = 50000
        go waited
            | waited >= 10000000 = pure ()
            | otherwise =
                getProcessExitCode process >>= \case
                    Just _ -> pure ()
                    Nothing -> threadDelay step >> go (waited + step)


hex :: ByteString -> String
hex = concatMap (\b -> map (intToDigit . fromIntegral) [b `div` 16, b `mod` 16]) . BS.unpack
