{- | hushway の起動と監督（設計書 9.9.3・9.9.4, NFR-SEC-014・NFR-REL-005）。

結合のテストは、ビルドした hushway（環境変数 @OWL_HUSHWAY@、なければ @crates/target/debug/hushway(.exe)@）を起動する。
-}
module Owl.Infrastructure.EngineSpec (spec) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Exception (bracket)
import Control.Monad (forever)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.UUID.Types (UUID, fromWords)
import System.Directory (doesFileExist, exeExtension)
import System.Environment (lookupEnv)
import System.FilePath ((<.>), (</>))
import System.Timeout (timeout)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Application.Command.Book.CreateBook (createBook)
import Owl.Application.Command.Env (CommandEnv, Committed)
import Owl.Application.Command.Error (AppError)
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Domain.Book (BookState)
import Owl.Domain.Shared.Actor (Actor (..))
import Owl.Infrastructure.Engine
import Owl.Infrastructure.Ipc.Message
import Owl.Infrastructure.OpenBook (Failure, OpenBook, openBook, runUseCase)
import Owl.Query.NetworkPulse
import Support.AppFixtures (createRequest, purchase)
import Support.Store (initializeTestBook)
import Support.TempDir (withTempDir)


data Seen = Heard Telemetry | Lost EngineStop
    deriving stock (Eq, Show)


peerA, peerB :: UUID
peerA = fromWords 0xa1a1a1a1 0x1111 0x2222 0x3333
peerB = fromWords 0xb2b2b2b2 0x4444 0x5555 0x6666


-- | 試験用の認証：Exporter と自分の Peer ID を並べたものを証明とする（鍵の代わり。本番では使わない）。
testAuth :: UUID -> Authenticator
testAuth self =
    Authenticator
        (\e _ _ -> pure (Just (exporterBytes e <> uuidBytes self)))
        (\e _ claimed proof -> pure (proof == exporterBytes e <> uuidBytes claimed))
    where
        uuidBytes = LBS.toStrict . UUID.toByteString


hushway :: IO FilePath
hushway = do
    path <-
        maybe ("crates" </> "target" </> "debug" </> "hushway" <.> exeExtension) id
            <$> lookupEnv "OWL_HUSHWAY"
    found <- doesFileExist path
    if found
        then pure path
        else fail ("hushway not found (cargo build -p hushway): " <> path)


loopback :: Text -> IO Address
loopback port = required "address" (parseAddress ("127.0.0.1:" <> port))


required :: String -> Maybe a -> IO a
required what = maybe (fail ("missing " <> what)) pure


-- | 監督を始め、届いたものを順に受け取る。
withWatched :: EngineConfig -> (Engine -> Chan Seen -> IO a) -> IO a
withWatched cfg body = do
    seen <- newChan
    withEngine cfg (EngineEvents (writeChan seen . Heard) (writeChan seen . Lost)) (`body` seen)


-- | 条件に合うものが届くまで待つ（10 秒で諦める）。それまでに届いたものも返す。
awaitSeen :: Chan Seen -> (Seen -> Maybe a) -> IO (Maybe a, [Seen])
awaitSeen = awaitSeenFor 10000000


-- | 次の一つが届くまで @limit@ マイクロ秒ずつ待つ。
awaitSeenFor :: Int -> Chan Seen -> (Seen -> Maybe a) -> IO (Maybe a, [Seen])
awaitSeenFor limit seen match = go []
    where
        go earlier =
            timeout limit (readChan seen) >>= \case
                Nothing -> pure (Nothing, reverse earlier)
                Just s -> maybe (go (s : earlier)) (\a -> pure (Just a, reverse (s : earlier))) (match s)


expectSeen :: Chan Seen -> String -> (Seen -> Maybe a) -> IO a
expectSeen seen what match =
    awaitSeen seen match >>= \case
        (Just a, _) -> pure a
        (Nothing, earlier) -> fail (what <> " not seen; got " <> show earlier)


-- | @limit@ マイクロ秒の間に届いたもの。届き続けても @limit@ で打ち切る。
collectFor :: Int -> Chan Seen -> IO [Seen]
collectFor limit seen = do
    box <- newIORef []
    _ <- timeout limit (forever (readChan seen >>= \s -> modifyIORef' box (s :)))
    reverse <$> readIORef box


listeningOn :: Seen -> Maybe Text
listeningOn = \case
    Heard (Listening addr) -> Just addr
    _ -> Nothing


config :: FilePath -> UUID -> Address -> [Address] -> Authenticator -> EngineConfig
config = EngineConfig


spec :: Spec
spec = do
    describe "checkHello" $ do
        let
            token = BS.pack [0 .. 31]
        it "NFR-SEC-014 accepts only the expected version and token" $ do
            checkHello token (Hello protocolVersion token) `shouldBe` True
            checkHello token (Hello (protocolVersion + 1) token) `shouldBe` False
            checkHello token (Hello protocolVersion (BS.pack (1 : [1 .. 31]))) `shouldBe` False
            checkHello token (Hello protocolVersion (BS.pack ([0 .. 30] <> [0]))) `shouldBe` False
            checkHello token (Hello protocolVersion (BS.take 31 token)) `shouldBe` False
            checkHello token (Hello protocolVersion (token <> BS.singleton 0)) `shouldBe` False
        it "NFR-SEC-014 does not take anything else for a hello" $
            checkHello token (ConnectionClosed 1) `shouldBe` False
    describe "restartAfter" $ do
        it "NFR-REL-005 retries a stopped or untrusted engine a few times, waiting longer each time" $ do
            map (restartAfter EngineCrashed) [0 .. 4]
                `shouldBe` [Just 1000000, Just 2000000, Just 4000000, Nothing, Nothing]
            map (restartAfter EngineUntrusted) [0 .. 3]
                `shouldBe` [Just 1000000, Just 2000000, Just 4000000, Nothing]
        it "does not retry what a restart cannot fix" $
            [ restartAfter stop n
            | stop <- [EngineMissing, ListenFailed AddressInUse, ListenFailed TlsFailure, PeerIdUnreadable]
            , n <- [0, 1]
            ]
                `shouldBe` replicate 8 Nothing
    describe "with hushway (Windows)" $ do
        it "NFR-REL-005 reports a missing executable once and does not retry" $ do
            any0 <- loopback "0"
            withWatched (config "no-such-hushway.exe" peerA any0 [] unregistered) \_ seen -> do
                expectSeen seen "missing" \case
                    Lost stop -> Just stop
                    _ -> Nothing
                    >>= (`shouldBe` EngineMissing)
                threadDelay 1500000
                timeout 100000 (readChan seen) >>= (`shouldBe` Nothing)
        it "NFR-REL-005 notices at once when the process exits without connecting" $ do
            any0 <- loopback "0"
            -- hushway でないプロセスは引数を読めずにすぐ終わる
            let
                notHushway = "C:\\Windows\\System32\\whoami.exe"
            withWatched (config notHushway peerA any0 [] unregistered) \_ seen -> do
                (stop, _) <- awaitSeenFor 3000000 seen \case
                    Lost s -> Just s
                    _ -> Nothing
                stop `shouldBe` Just EngineCrashed
        it "FR-SYN-003 starts hushway, which listens where it was told" $ do
            exe <- hushway
            any0 <- loopback "0"
            withWatched (config exe peerA any0 [] unregistered) \_ seen -> do
                addr <- expectSeen seen "listening" listeningOn
                T.isPrefixOf "127.0.0.1:" addr `shouldBe` True
                addr `shouldNotBe` "127.0.0.1:0"
        it "NFR-REL-005 says why it cannot listen, and does not retry" $ do
            exe <- hushway
            any0 <- loopback "0"
            withWatched (config exe peerA any0 [] unregistered) \_ first -> do
                addr <- expectSeen first "listening" listeningOn
                taken <- required "address" (parseAddress addr)
                withWatched (config exe peerB taken [] unregistered) \_ second -> do
                    expectSeen second "listen failure" \case
                        Lost stop -> Just stop
                        _ -> Nothing
                        >>= (`shouldBe` ListenFailed AddressInUse)
                    threadDelay 1500000
                    timeout 100000 (readChan second) >>= (`shouldBe` Nothing)
        it "FR-SYN-003 two devices authenticate each other through owl and hear each other's announcements" $ do
            exe <- hushway
            any0 <- loopback "0"
            withWatched (config exe peerA any0 [] (testAuth peerA)) \alice aliceSeen -> do
                addr <- expectSeen aliceSeen "alice listening" listeningOn
                aliceAt <- required "address" (parseAddress addr)
                withWatched (config exe peerB any0 [aliceAt] (testAuth peerB)) \_ bobSeen -> do
                    expectSeen bobSeen "bob authenticated alice" \case
                        Heard (Authenticated _ p) -> Just p
                        _ -> Nothing
                        >>= (`shouldBe` peerA)
                    expectSeen aliceSeen "alice authenticated bob" \case
                        Heard (Authenticated _ p) -> Just p
                        _ -> Nothing
                        >>= (`shouldBe` peerB)
                    announce alice 5 (BS.replicate 32 0x77) `shouldReturn` True
                    expectSeen bobSeen "bob heard alice" \case
                        Heard (GossipHeard _ origin n) -> Just (origin, n)
                        _ -> Nothing
                        >>= (`shouldBe` (peerA, 5))
        it "FR-SYN-003 NFR-SEC-014 owl refuses a proof that does not verify, and nobody is authenticated" $ do
            exe <- hushway
            any0 <- loopback "0"
            let
                forger = Authenticator (\_ _ _ -> pure (Just (BS.replicate 48 0x66))) (\_ _ _ _ -> pure True)
            withWatched (config exe peerA any0 [] (testAuth peerA)) \_ aliceSeen -> do
                addr <- expectSeen aliceSeen "alice listening" listeningOn
                aliceAt <- required "address" (parseAddress addr)
                withWatched (config exe peerB any0 [aliceAt] forger) \_ _ -> do
                    (refused, earlier) <- awaitSeen aliceSeen \case
                        Heard (AuthRejected _ reason) -> Just reason
                        _ -> Nothing
                    refused `shouldBe` Just LocalRefused
                    [p | Heard (Authenticated _ p) <- earlier] `shouldBe` []
        it "FR-SYN-003 a device hears of records committed to the other device's book" $ do
            exe <- hushway
            any0 <- loopback "0"
            withTempDir \book ->
                withWatched (config exe peerA any0 [] (testAuth peerA)) \alice aliceSeen ->
                    bracket (forkIO (watchBook 50000 book peerA alice)) killThread \_ -> do
                        addr <- expectSeen aliceSeen "alice listening" listeningOn
                        aliceAt <- required "address" (parseAddress addr)
                        withWatched (config exe peerB any0 [aliceAt] (testAuth peerB)) \_ bobSeen -> do
                            _ <- expectSeen bobSeen "bob authenticated alice" \case
                                Heard (Authenticated _ p) -> Just p
                                _ -> Nothing
                            -- 帳簿の作成（Manifest の 1 番）
                            created <- recorded =<< runUseCase' book (\env st -> createBook env st createRequest)
                            expectSeen bobSeen "bob heard the first record" \case
                                Heard (GossipHeard _ origin n) -> Just (origin, n)
                                _ -> Nothing
                                >>= (`shouldBe` (peerA, 1))
                            -- 取引の記録（Manifest の 2 番）
                            _ <- recorded =<< runUseCase created \env st -> recordTransaction env st purchase
                            expectSeen bobSeen "bob heard the second record" \case
                                Heard (GossipHeard _ origin n) -> Just (origin, n)
                                _ -> Nothing
                                >>= (`shouldBe` (peerA, 2))
                            -- 変わらない間は告知し直さない
                            sent <- collectFor 500000 aliceSeen
                            length [n | Heard (Announced n _) <- sent, n == 2] `shouldBe` 1
        it "FR-SYN-003 NFR-REL-005 an announcement made before hushway is up is sent once it is" $ do
            exe <- hushway
            any0 <- loopback "0"
            withWatched (config exe peerA any0 [] (testAuth peerA)) \alice aliceSeen -> do
                announce alice 3 (BS.replicate 32 0x33) `shouldReturn` False
                addr <- expectSeen aliceSeen "alice listening" listeningOn
                aliceAt <- required "address" (parseAddress addr)
                withWatched (config exe peerB any0 [aliceAt] (testAuth peerB)) \_ bobSeen ->
                    expectSeen bobSeen "bob heard the early announcement" \case
                        Heard (GossipHeard _ origin n) -> Just (origin, n)
                        _ -> Nothing
                        >>= (`shouldBe` (peerA, 3))
        it "FR-SYN-003 NFR-SEC-014 an unregistered device declines, and nobody is authenticated" $ do
            exe <- hushway
            any0 <- loopback "0"
            withWatched (config exe peerA any0 [] (testAuth peerA)) \_ aliceSeen -> do
                addr <- expectSeen aliceSeen "alice listening" listeningOn
                aliceAt <- required "address" (parseAddress addr)
                withWatched (config exe peerB any0 [aliceAt] unregistered) \_ bobSeen -> do
                    (declined, earlier) <- awaitSeen bobSeen \case
                        Heard (AuthRejected _ reason) -> Just reason
                        _ -> Nothing
                    declined `shouldBe` Just LocalDeclined
                    [p | Heard (Authenticated _ p) <- earlier] `shouldBe` []
                    threadDelay 500000
                    (fromAlice, _) <- awaitSeenFor 500000 aliceSeen \case
                        Heard (Authenticated _ p) -> Just p
                        _ -> Nothing
                    fromAlice `shouldBe` Nothing


-- | 端末 A として帳簿を開いてユースケースを保存する。
runUseCase'
    :: FilePath
    -> (CommandEnv -> BookState -> Either AppError (Committed r))
    -> IO (Either Failure (OpenBook, r))
runUseCase' book useCase = do
    initializeTestBook peerA book
    openBook peerA (User "owner") book >>= either (fail . show) (`runUseCase` useCase)


recorded :: Either Failure (OpenBook, r) -> IO OpenBook
recorded = either (fail . show) (pure . fst)
