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
    , SyncHandler (..)
    , EvidencePiece (..)
    , noSync
    , unregistered
    , EngineConfig (..)
    , EngineEvents (..)
    , Engine
    , withEngine
    , announce
    , fetchEvidence
    , syncNow
    , announceLease
    , scanStorage
    , ScanOutcome (..)
    , givenUp
    , watchBook
    , checkHello
    , sameToken
    , restartAfter
    , exitedOrTimedOut
    , hex
    )
where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar
    ( MVar
    , modifyMVar
    , modifyMVar_
    , newEmptyMVar
    , newMVar
    , putMVar
    , readMVar
    , takeMVar
    , tryReadMVar
    )
import Control.Exception (IOException, bracket, finally, try)
import Data.Bits (xor, (.|.))
import Data.ByteString (ByteString)
import Data.Char (intToDigit)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.UUID.Types (UUID, toWords)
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
import System.Timeout (timeout)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map

import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Ipc.Message
import Infrastructure.Ipc.Pipe
import Infrastructure.Store.Manifest (manifestAnnouncement)
import Query.NetworkPulse (ConnRole, EngineStop (..), Telemetry (..))


-- | Peer の認証の署名と検証（設計書 9.9.4）。鍵は owl の中にだけある。
data Authenticator = Authenticator {
    -- 自分の証明（Exporter・自分の役割・相手が名乗る Peer ID に署名する）。出せなければ 'Nothing'
    authProve :: Exporter -> ConnRole -> UUID -> IO (Maybe ByteString)
    , authVerify :: Exporter -> ConnRole -> UUID -> ByteString -> IO Bool
    -- ^ 相手の証明を検証する
    , authPair :: UUID -> IO (Maybe ByteString)
    -- ^ 認証の後に相手へ渡すペアリングの値（9.10.3）。なければ 'Nothing'
    , authPaired :: UUID -> ByteString -> IO (Maybe ByteString)
    -- ^ 認証の後に相手から届いたペアリングの値。返した値は相手へ送り返す
    }


{- | Organization・Membership にまだ登録していない端末。証明を出さず（辞退する）、相手の証明も受け入れない。
正しくない相手を認証済みとして見せない。
-}
unregistered :: Authenticator
unregistered =
    Authenticator
        (\_ _ _ -> pure Nothing)
        (\_ _ _ _ -> pure False)
        (\_ -> pure Nothing)
        (\_ _ -> pure Nothing)


{- | 同期の受け渡し（9.11）。hushway は暗号化オブジェクトと告知だけを運び、
中身の検証・昇格・原本の提供は owl がここで行う。
-}
data SyncHandler = SyncHandler {
    -- 在庫のオブジェクト ID
    syncInventory :: IO [UUID]
    , syncObject :: UUID -> IO (Maybe (Bool, ByteString))
    , -- 自端末の Manifest（seq とバイト列）
      syncManifest :: IO (Maybe (Word64, ByteString))
    , -- 受け取ったオブジェクト（送った端末・オブジェクト ID・バイト列）
      syncReceived :: UUID -> UUID -> ByteString -> IO ()
    , syncReceivedManifest :: UUID -> ByteString -> IO ()
    , -- 原本の要求（要求した端末・証憑 ID・位置）→ 区切りか拒否の理由
      syncEvidence :: UUID -> UUID -> Word64 -> IO (Either Word64 EvidencePiece)
    , -- 原本の区切りが届いた
      syncEvidenceChunk :: EvidencePiece -> IO ()
    , syncEvidenceFailed :: UUID -> UUID -> Word64 -> IO ()
    , -- 認証が済んだ端末
      syncAuthenticated :: UUID -> IO ()
    , -- Discovery Lease の告知が届いた（送った端末・不透明な告知。検証は受け手）
      syncLeaseAnnounced :: UUID -> ByteString -> IO ()
    }


-- | 原本の区切り。転送鍵は EEK で包装し、区切りごとに ChunkHash を付ける（9.11.8）。
data EvidencePiece = EvidencePiece {
    piecePeer :: UUID
    , pieceEvidence :: UUID
    , pieceOffset :: Word64
    , pieceTotal :: Word64
    , pieceWrappedKey :: ByteString
    , pieceNonce :: ByteString
    , pieceCiphertext :: ByteString
    , pieceHash :: ByteString
    }
    deriving stock (Eq, Show)


noSync :: SyncHandler
noSync =
    SyncHandler
        (pure [])
        (const (pure Nothing))
        (pure Nothing)
        (\_ _ _ -> pure ())
        (\_ _ -> pure ())
        (\_ _ _ -> pure (Left 1))
        (const (pure ()))
        (\_ _ _ -> pure ())
        (const (pure ()))
        (\_ _ -> pure ())


data EngineConfig = EngineConfig {
    engineExecutable :: FilePath
    , enginePeer :: UUID
    , engineListen :: Address
    , engineDial :: [Address]
    , engineAuthenticator :: Authenticator
    , engineDiscovery :: ByteString
    -- ^ mDNS に載せる不透明な組織の値（32 バイト）。空なら発見しない
    , engineSync :: SyncHandler
    }


data EngineEvents = EngineEvents {
    onTelemetry :: Telemetry -> IO ()
    , onStopped :: EngineStop -> IO ()
    }


-- | 動いている hushway（起動し直したら次の hushway）への指示の口と、最後に告知した帳簿の要約。
data Engine = Engine {
    engineCurrent :: MVar (Maybe Pipes)
    , engineLatest :: MVar (Maybe (Word64, ByteString))
    , engineGivenUp :: MVar EngineStop
    , engineScans :: MVar (Word64, Map.Map Word64 (MVar ScanOutcome, [ScanCandidate]))
    -- ^ 走査の要求番号と、応答を待つ場所（候補は分割して届く）
    }


-- | hushway を監督しながら @body@ を行う。@body@ が終われば hushway を止める。
withEngine :: EngineConfig -> EngineEvents -> (Engine -> IO a) -> IO a
withEngine config events body = do
    engine <- Engine <$> newMVar Nothing <*> newMVar Nothing <*> newEmptyMVar <*> newMVar (0, Map.empty)
    bracket (forkIO (supervise config events engine >>= putMVar (engineGivenUp engine))) killThread \_ -> body engine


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


-- | 認証済みの相手に原本の取得を求める（9.11.8）。hushway が動いていなければ 'False'。
fetchEvidence :: Engine -> UUID -> UUID -> Word64 -> IO Bool
fetchEvidence engine peer evidence offset =
    readMVar (engineCurrent engine) >>= \case
        Nothing -> pure False
        Just pipes ->
            either (const False) (const True)
                <$> writeMessage pipes (encodeToEngine (FetchEvidence peer evidence offset))


-- | 認証済みの相手と今すぐ Anti-Entropy の照合をする。
syncNow :: Engine -> IO Bool
syncNow engine =
    readMVar (engineCurrent engine) >>= \case
        Nothing -> pure False
        Just pipes ->
            either (const False) (const True) <$> writeMessage pipes (encodeToEngine (SyncNow 0))


{- | Discovery Lease の告知を認証済みの端末へ送る（6.21.5）。
告知は owl が署名した不透明なバイト列で、hushway は中身を解釈しない。
hushway が動いていなければ 'False'（告知は期限付きなので、再送は呼び出し側が決める）。
-}
announceLease :: Engine -> ByteString -> IO Bool
announceLease engine announcement
    | BS.null announcement || BS.length announcement > 1024 = pure False
    | otherwise =
        readMVar (engineCurrent engine) >>= \case
            Nothing -> pure False
            Just pipes ->
                either (const False) (const True)
                    <$> writeMessage pipes (encodeToEngine (LeaseAnnounce announcement))


-- | 保存先の走査の結果。失敗は空の候補とは区別する。
data ScanOutcome
    = ScanDone [ScanCandidate] Word64 Bool
    | ScanFailed ScanFailure
    deriving stock (Eq, Show)


{- | hushway に保存先のフォルダを走査させる（6.21.5・9.9.2）。

候補の場所・大きさ・ハッシュだけを受け取り、平文の中身は流れない。
hushway が動いていない・時間切れの場合は 'Nothing'（走査できなかったことを
空の結果として見せない）。上限は呼び出し側が決め、hushway が範囲を確かめる。
-}
scanStorage
    :: Engine
    -> Text
    -- ^ 保存先のフォルダ
    -> (Word64, Word64, Word64, Bool)
    -- ^ 件数上限・深さ上限・全体ハッシュの大きさ上限・全体ハッシュを読むか
    -> IO (Maybe ScanOutcome)
scanStorage engine root (entries, depth, fileBytes, full) = do
    reply <- newEmptyMVar
    request <- modifyMVar (engineScans engine) \(next, pending) ->
        pure ((next + 1, Map.insert (next + 1) (reply, []) pending), next + 1)
    sent <-
        readMVar (engineCurrent engine) >>= \case
            Nothing -> pure False
            Just pipes ->
                either (const False) (const True)
                    <$> writeMessage pipes (encodeToEngine (ScanStorage request root entries depth fileBytes full))
    if not sent
        then Nothing <$ forget request
        else do
            outcome <- timeout scanTimeoutMicros (takeMVar reply)
            case outcome of
                Just result -> pure (Just result)
                Nothing -> Nothing <$ forget request
    where
        forget request =
            modifyMVar_ (engineScans engine) \(next, pending) ->
                pure (next, Map.delete request pending)
        -- 大きな保存先の全体ハッシュは時間がかかる。10 分で打ち切る。
        scanTimeoutMicros = 10 * 60 * 1000000


uuidBytes' :: UUID -> ByteString
uuidBytes' = BS.pack . uuidWords
    where
        uuidWords u =
            let
                (a, b, c, d) = toWords u
            in
                concatMap wordBytes [a, b, c, d]
        wordBytes w =
            [ fromIntegral (w `div` 16777216)
            , fromIntegral (w `div` 65536)
            , fromIntegral (w `div` 256)
            , fromIntegral w
            ]


-- | 起動し直すのを諦めていれば、最後に止まった理由（'onStopped' で知らせた後に分かる）。
givenUp :: Engine -> IO (Maybe EngineStop)
givenUp = tryReadMVar . engineGivenUp


-- | hushway の名乗り：版が一致し、トークンが一致する（定数時間で比べる）。
checkHello :: ByteString -> FromEngine -> Bool
checkHello token = \case
    Hello version offered -> version == protocolVersion && sameToken token offered
    _ -> False


-- | セッショントークンが一致する（長さが同じで、中身を定数時間で比べる）。
sameToken :: ByteString -> ByteString -> Bool
sameToken token offered =
    BS.length offered == BS.length token
        && BS.foldl' (.|.) 0 (BS.packZipWith xor offered token) == 0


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


-- | 起動し直しながら動かし続け、諦めたら最後の理由を返す。
supervise :: EngineConfig -> EngineEvents -> Engine -> IO EngineStop
supervise config events engine = go 0
    where
        go failures = do
            (stop, listened) <- runOnce config events engine
            onStopped events stop
            let
                failures' = if listened then 0 else failures + 1
            case restartAfter stop failures' of
                Nothing -> pure stop
                Just delay -> threadDelay delay >> go failures'


-- | hushway を一度起動し、止まるまで仲立ちする。止まった理由と、待受まで至ったか。
runOnce :: EngineConfig -> EngineEvents -> Engine -> IO (EngineStop, Bool)
runOnce config events engine = do
    name <- newPipeName
    openPipes name >>= \case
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
                        (proc (engineExecutable config) ["--pipe", name]) {
                            std_in = CreatePipe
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
                            ( Start (enginePeer config) (engineListen config) (engineDiscovery config)
                                : map Connect (engineDial config)
                            )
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
                        relay pipes inbox listened challenges
                    ConnectionClosed conn -> relay pipes inbox listened (Map.delete conn challenges)
                    PeerAuthenticated conn peer -> do
                        syncAuthenticated (engineSync config) peer
                        payload <- authPair (engineAuthenticator config) peer
                        case payload >>= limitedPair of
                            Just bytes -> send pipes (PairPayload conn bytes)
                            Nothing -> pure ()
                        relay pipes inbox listened challenges
                    PairReceived conn payload -> do
                        reply <- case Map.lookup conn challenges of
                            Just (_, _, claimed) ->
                                authPaired (engineAuthenticator config) claimed payload
                            Nothing -> pure Nothing
                        case reply >>= limitedPair of
                            Just bytes -> send pipes (PairPayload conn bytes)
                            Nothing -> pure ()
                        relay pipes inbox listened challenges
                    ManifestAnnounced {} -> do
                        send pipes (SyncNow 0)
                        relay pipes inbox listened challenges
                    InventoryRequest request -> do
                        ids <- syncInventory (engineSync config)
                        send pipes (Inventory request (BS.concat (map uuidBytes' ids)))
                        relay pipes inbox listened challenges
                    ObjectRequest request objectId -> do
                        body <- syncObject (engineSync config) objectId
                        send
                            pipes
                            ( maybe
                                (ObjectMissing request objectId)
                                (\(priority, bytes) -> ObjectData request objectId bytes priority)
                                body
                            )
                        relay pipes inbox listened challenges
                    ManifestRequest request -> do
                        manifest <- syncManifest (engineSync config)
                        case manifest of
                            Just (manifestSeq, body) -> send pipes (ManifestData request manifestSeq body)
                            Nothing -> send pipes (ManifestData request 0 BS.empty)
                        relay pipes inbox listened challenges
                    ReceivedObject _ from objectId _hash body -> do
                        syncReceived (engineSync config) from objectId body
                        relay pipes inbox listened challenges
                    ReceivedManifest _ from body -> do
                        syncReceivedManifest (engineSync config) from body
                        relay pipes inbox listened challenges
                    EvidenceRequest request _conn from evidence offset -> do
                        piece <- syncEvidence (engineSync config) from evidence offset
                        case piece of
                            Left reason -> send pipes (EvidenceRefused request reason)
                            Right p ->
                                send
                                    pipes
                                    ( EvidenceData
                                        request
                                        (pieceOffset p)
                                        (pieceTotal p)
                                        (pieceWrappedKey p)
                                        (pieceNonce p)
                                        (pieceCiphertext p)
                                        (pieceHash p)
                                    )
                        relay pipes inbox listened challenges
                    EvidenceChunk _ from evidence offset total wrapped nonce ciphertext hash -> do
                        syncEvidenceChunk
                            (engineSync config)
                            (EvidencePiece from evidence offset total wrapped nonce ciphertext hash)
                        relay pipes inbox listened challenges
                    EvidenceFailed from evidence reason -> do
                        syncEvidenceFailed (engineSync config) from evidence reason
                        relay pipes inbox listened challenges
                    LeaseAnnounced _conn from announcement -> do
                        syncLeaseAnnounced (engineSync config) from announcement
                        relay pipes inbox listened challenges
                    ScanResult request candidates skipped truncated failure done -> do
                        deliverScan engine request candidates skipped truncated failure done
                        relay pipes inbox listened challenges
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
        limitedPair payload
            | BS.length payload <= pairPayloadLimit = Just payload
            | otherwise = Nothing


-- | 走査の応答を集め、最後の分割で待っている呼び出しへ渡す。知らない要求番号は捨てる。
deliverScan
    :: Engine -> Word64 -> [ScanCandidate] -> Word64 -> Bool -> Maybe ScanFailure -> Bool -> IO ()
deliverScan engine request candidates skipped truncated failure done = do
    ready <- modifyMVar (engineScans engine) \(next, pending) ->
        case Map.lookup request pending of
            Nothing -> pure ((next, pending), Nothing)
            Just (reply, gathered)
                | not done ->
                    pure ((next, Map.insert request (reply, gathered <> candidates) pending), Nothing)
                | otherwise ->
                    pure
                        ( (next, Map.delete request pending)
                        , Just
                            ( reply
                            , case failure of
                                Just problem -> ScanFailed problem
                                Nothing -> ScanDone (gathered <> candidates) skipped truncated
                            )
                        )
    case ready of
        Just (reply, outcome) -> putMVar reply outcome
        Nothing -> pure ()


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


-- | 子プロセス（hushway・shittaka）が接続してくるのを待つのをやめるとき：プロセスが終わったか、上限（10 秒）を過ぎた。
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
