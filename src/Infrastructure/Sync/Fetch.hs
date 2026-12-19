{- | 原本の明示的な取得の実行（@owl evidence fetch@、設計書 9.11.8）。

hushway をこの取得のためだけに起動し（待ち受けは空きポート）、認証済みの相手に
区切りごとに原本を求め、復号して組み立て、ContentHash を照合してから自端末の
保存先へ書き、所在と検証を記録する。原本は自動では複製しない。相手が原本を
持っていなければ、次の認証済み候補に続き（取得済みの位置）から求める。
-}
module Infrastructure.Sync.Fetch
    ( FetchError (..)
    , FetchResult (..)
    , fetchOriginal

      -- * 区切りの組み立て（純粋）
    , EvidenceAssembly
    , emptyEvidenceAssembly
    , addEvidenceChunk
    , assemblyNextOffset
    , assemblyTotal
    , assemblyComplete
    , assemblyBytes
    )
where

import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Concurrent.MVar (newEmptyMVar, tryPutMVar)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe, isNothing)
import Data.Set (Set)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Timeout (timeout)

import Data.ByteString qualified as BS
import Data.Set qualified as Set

import Domain.Book (bookEvidence, bookMembership)
import Domain.Membership
    ( Permission (RetrieveEvidence)
    , findAllMembers
    , hasPermissionAt
    , memberPeer
    , memberRevokedAt
    , membershipEpoch
    , membershipOrganization
    )
import Domain.Shared.Actor (Actor, actorNameText)
import Domain.Shared.Id (Id (..), Kind (KPeer))
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Engine
    ( Engine
    , EngineConfig (..)
    , EngineEvents (..)
    , EvidencePiece (..)
    , SyncHandler (..)
    , fetchEvidence
    , givenUp
    , withEngine
    )
import Infrastructure.Ipc.Message (Address, parseAddress)
import Infrastructure.Membership (membershipAuthenticator)
import Infrastructure.OpenBook.Session (OpenBook (..), StoreError, openBook)
import Infrastructure.Originals
    ( OriginalError (..)
    , defaultDisk
    , readLocalOriginal
    , recordFetchedOriginalFile
    )
import Infrastructure.Sync.Handler (bookSyncHandler, discoveryValue, openEvidencePiece)
import Query.NetworkPulse (EngineStop)

import Domain.Evidence qualified as E


data FetchError
    = -- | 読めない接続先アドレス
      FetchBadAddress Text
    | -- | 帳簿がまだ作られていない
      FetchNoBook
    | -- | 証憑が帳簿にない
      FetchEvidenceNotFound E.EvidenceId
    | -- | 指定した相手が現役の構成員でない（自端末・失効済みを含む）
      FetchPeerUnavailable (Id 'KPeer)
    | -- | 取得先の候補（他の現役端末）がいない、または組織がない
      FetchNoCandidate
    | -- | この端末に原本取得の権限がない
      FetchNotPermitted
    | -- | hushway が動かない
      FetchEngineUnavailable EngineStop
    | -- | 認証済みの候補が現れない、または区切りが届かないまま時間切れ
      FetchTimedOut
    | -- | 相手が断った（理由の番号は Handler のもの：1 読込不可・2 権限・3 原本なし・4 位置・5 暗号化不可）
      FetchRefused UUID Word64
    | -- | 区切りの位置・全体の長さがつながらない
      FetchInvalidPiece
    | -- | 区切りを復号できない（鍵・改ざん）
      FetchDecryptFailed
    | -- | 組み立てた原本の ContentHash が証憑と合わない（保存していない）
      FetchHashMismatch
    | -- | 取得後の記録で帳簿を読めない
      FetchStore StoreError
    | -- | 保存・記録の失敗
      FetchOriginal OriginalError
    deriving stock (Eq, Show)


data FetchResult = FetchResult {
    fetchedEvidence :: E.EvidenceId
    , fetchedFrom :: Maybe UUID
    -- ^ 取得した相手。自端末に既にあった場合は 'Nothing'
    , fetchedBytes :: Int
    , fetchedAlreadyLocal :: Bool
    }
    deriving stock (Eq, Show)


-- * 区切りの組み立て


{- | 取得中の原本。区切りは順にだけ受け付け、全体の長さは最初の区切りで固定する。
平文はメモリ上だけに持ち、完了してハッシュが合うまで保存しない。区切りは逆順に持つ。
-}
data EvidenceAssembly = EvidenceAssembly {
    assemblyChunks :: [ByteString]
    , assemblyNextOffset :: Word64
    , assemblyTotal :: Maybe Word64
    }
    deriving stock (Eq, Show)


emptyEvidenceAssembly :: EvidenceAssembly
emptyEvidenceAssembly = EvidenceAssembly [] 0 Nothing


{- | 復号した区切りを足す。位置が続きでない、全体の長さが変わる、
全体を超える、途中で空の区切りが来る場合は 'Nothing'。
-}
addEvidenceChunk
    :: EvidenceAssembly -> Word64 -> Word64 -> ByteString -> Maybe EvidenceAssembly
addEvidenceChunk assembly offset total chunk
    | offset /= assemblyNextOffset assembly = Nothing
    | maybe False (/= total) (assemblyTotal assembly) = Nothing
    | offset > total = Nothing
    | fromIntegral (BS.length chunk) > total - offset = Nothing
    | BS.null chunk && offset < total = Nothing
    | otherwise =
        Just
            EvidenceAssembly {
                assemblyChunks = chunk : assemblyChunks assembly
                , assemblyNextOffset = offset + fromIntegral (BS.length chunk)
                , assemblyTotal = Just total
                }


assemblyComplete :: EvidenceAssembly -> Bool
assemblyComplete assembly =
    assemblyTotal assembly == Just (assemblyNextOffset assembly)


assemblyBytes :: EvidenceAssembly -> ByteString
assemblyBytes = BS.concat . reverse . assemblyChunks


-- * 取得の実行


data FetchEvent
    = AuthenticatedPeer UUID
    | PieceArrived EvidencePiece
    | PieceRefused UUID UUID Word64


{- | 原本を取得する。実行ファイル・鍵の置き場・この端末・主体・帳簿・
保存先（省略時は帳簿の @originals/@）・証憑・取得先（省略時は認証できた候補）・
接続先アドレスの順。自端末の保存先に既にあれば、通信せずにその旨を返す。
-}
fetchOriginal
    :: FilePath
    -> KeyStore
    -> UUID
    -> Actor
    -> FilePath
    -> Maybe FilePath
    -> E.EvidenceId
    -> Maybe (Id 'KPeer)
    -> [Text]
    -> IO (Either FetchError FetchResult)
fetchOriginal exe keys peer actor root directory evidenceId wanted dialTexts =
    case traverse parseAddress dialTexts of
        Nothing -> pure (Left (FetchBadAddress (firstBad dialTexts)))
        Just dials ->
            openBook keys peer actor root >>= \case
                Left err -> pure (Left (FetchStore err))
                Right session
                    | isNothing (openedRepository session) -> pure (Left FetchNoBook)
                    | isNothing (E.findEvidence evidenceId (bookEvidence (openedState session))) ->
                        pure (Left (FetchEvidenceNotFound evidenceId))
                    | otherwise -> do
                        let
                            disk = fromMaybe (defaultDisk session) directory
                        local <- readLocalOriginal session disk evidenceId
                        case local of
                            Just bytes ->
                                pure
                                    ( Right
                                        ( FetchResult
                                            evidenceId
                                            Nothing
                                            (BS.length bytes)
                                            True
                                        )
                                    )
                            Nothing -> fetchFromPeers exe keys peer actor root disk session evidenceId wanted dials
    where
        firstBad texts = case filter (isNothing . parseAddress) texts of
            bad : _ -> bad
            [] -> mempty


fetchFromPeers
    :: FilePath
    -> KeyStore
    -> UUID
    -> Actor
    -> FilePath
    -> FilePath
    -> OpenBook
    -> E.EvidenceId
    -> Maybe (Id 'KPeer)
    -> [Address]
    -> IO (Either FetchError FetchResult)
fetchFromPeers exe keys peer actor root disk session evidenceId wanted dials
    | isNothing (membershipOrganization membership) = pure (Left FetchNoCandidate)
    | not (hasPermissionAt (Id peer) RetrieveEvidence epoch membership) =
        pure (Left FetchNotPermitted)
    | null candidates = pure (Left FetchNoCandidate)
    | Just target <- wanted
    , target `notElem` candidates =
        pure (Left (FetchPeerUnavailable target))
    | otherwise = do
        events <- newChan
        authenticated <- newIORef Set.empty
        stopped <- newEmptyMVar
        discovery <- discoveryValue keys root peer actor
        let
            handler =
                (bookSyncHandler keys root peer actor) {
                    syncEvidenceChunk = writeChan events . PieceArrived
                    , syncEvidenceFailed = \from evidence reason ->
                        writeChan events (PieceRefused from evidence reason)
                    , syncAuthenticated = writeChan events . AuthenticatedPeer
                    }
            config =
                EngineConfig {
                    engineExecutable = exe
                    , enginePeer = peer
                    , engineListen = listenAddress
                    , engineDial = dials
                    , engineAuthenticator = membershipAuthenticator keys root peer
                    , engineDiscovery = discovery
                    , engineSync = handler
                    }
            engineEvents =
                EngineEvents
                    (const (pure ()))
                    (void . tryPutMVar stopped)
        outcome <-
            withEngine config engineEvents \engine ->
                tryCandidates
                    engine
                    events
                    authenticated
                    keys
                    session
                    evidenceId
                    (maybe candidates (\target -> [target]) wanted)
                    emptyEvidenceAssembly
                    Nothing
        case outcome of
            Left err -> pure (Left err)
            Right (from, assembly) -> recordFetched keys peer actor root disk evidenceId from assembly
    where
        membership = bookMembership (openedState session)
        epoch = membershipEpoch membership
        candidates =
            [ memberPeer member
            | member <- findAllMembers membership
            , isNothing (memberRevokedAt member)
            , memberPeer member /= Id peer
            ]
        -- 空きポートで待ち受ける（同期のプロセスとぶつからない。接続は --dial と発見で始める）
        listenAddress = case parseAddress "0.0.0.0:0" of
            Just address -> address
            Nothing -> error "listen address"


recordFetched
    :: KeyStore
    -> UUID
    -> Actor
    -> FilePath
    -> FilePath
    -> E.EvidenceId
    -> UUID
    -> EvidenceAssembly
    -> IO (Either FetchError FetchResult)
recordFetched keys peer actor root disk evidenceId from assembly =
    -- 同期で帳簿が進んでいることがあるので、記録の前に開き直す
    openBook keys peer actor root >>= \case
        Left err -> pure (Left (FetchStore err))
        Right session -> do
            let
                bytes = assemblyBytes assembly
                custodian = actorNameText actor
            recorded <- recordFetchedOriginalFile session disk evidenceId custodian bytes
            pure case recorded of
                Right _ -> Right (FetchResult evidenceId (Just from) (BS.length bytes) False)
                Left OutputMismatch -> Left FetchHashMismatch
                Left err -> Left (FetchOriginal err)


-- | 認証できた候補から順に試す。原本がない相手では、続きの位置から次の候補に求める。
tryCandidates
    :: Engine
    -> Chan FetchEvent
    -> IORef (Set UUID)
    -> KeyStore
    -> OpenBook
    -> E.EvidenceId
    -> [Id 'KPeer]
    -> EvidenceAssembly
    -> Maybe FetchError
    -> IO (Either FetchError (UUID, EvidenceAssembly))
tryCandidates engine events authenticated keys session evidenceId candidates assembly lastError =
    waitCandidate engine events authenticated candidates authWaitMs >>= \case
        Left err -> pure (Left (fromMaybe err lastError))
        Right Nothing -> pure (Left (fromMaybe FetchTimedOut lastError))
        Right (Just candidate@(Id from)) ->
            fetchChunks engine events authenticated keys session evidenceId from assembly >>= \case
                Right done -> pure (Right (from, done))
                Left err@(FetchRefused _ reason)
                    | reason == 2 -> pure (Left err)
                    | otherwise ->
                        tryCandidates
                            engine
                            events
                            authenticated
                            keys
                            session
                            evidenceId
                            (filter (/= candidate) candidates)
                            assembly
                            (Just err)
                Left err -> pure (Left err)


fetchChunks
    :: Engine
    -> Chan FetchEvent
    -> IORef (Set UUID)
    -> KeyStore
    -> OpenBook
    -> E.EvidenceId
    -> UUID
    -> EvidenceAssembly
    -> IO (Either FetchError EvidenceAssembly)
fetchChunks engine events authenticated keys session evidenceId@(Id evidence) from assembly
    | assemblyComplete assembly = pure (Right assembly)
    | otherwise = do
        sent <- fetchEvidence engine from evidence (assemblyNextOffset assembly)
        if not sent
            then engineFailure engine
            else
                waitPiece engine events authenticated from evidence chunkWaitMs >>= \case
                    Left err -> pure (Left err)
                    Right (Left reason) -> pure (Left (FetchRefused from reason))
                    Right (Right piece) -> do
                        plain <- openEvidencePiece keys session piece
                        case plain of
                            Nothing -> pure (Left FetchDecryptFailed)
                            Just chunk ->
                                case addEvidenceChunk
                                    assembly
                                    (pieceOffset piece)
                                    (pieceTotal piece)
                                    chunk of
                                    Nothing -> pure (Left FetchInvalidPiece)
                                    Just assembly' ->
                                        fetchChunks
                                            engine
                                            events
                                            authenticated
                                            keys
                                            session
                                            evidenceId
                                            from
                                            assembly'


-- | 候補のうち認証済みのものが現れるまで待つ。既に認証済みならすぐ返す。
waitCandidate
    :: Engine
    -> Chan FetchEvent
    -> IORef (Set UUID)
    -> [Id 'KPeer]
    -> Int
    -> IO (Either FetchError (Maybe (Id 'KPeer)))
waitCandidate engine events authenticated candidates budget = do
    known <- readIORef authenticated
    case filter (\(Id candidate) -> candidate `Set.member` known) candidates of
        candidate : _ -> pure (Right (Just candidate))
        []
            | budget <= 0 -> pure (Right Nothing)
            | otherwise ->
                nextEvent engine events pollMs >>= \case
                    Left err -> pure (Left err)
                    Right Nothing -> waitCandidate engine events authenticated candidates (budget - pollMs)
                    Right (Just event) -> do
                        noteEvent authenticated event
                        waitCandidate engine events authenticated candidates (budget - pollMs)


waitPiece
    :: Engine
    -> Chan FetchEvent
    -> IORef (Set UUID)
    -> UUID
    -> UUID
    -> Int
    -> IO (Either FetchError (Either Word64 EvidencePiece))
waitPiece engine events authenticated from evidence budget
    | budget <= 0 = pure (Left FetchTimedOut)
    | otherwise =
        nextEvent engine events pollMs >>= \case
            Left err -> pure (Left err)
            Right Nothing -> waitPiece engine events authenticated from evidence (budget - pollMs)
            Right (Just event) -> do
                noteEvent authenticated event
                case event of
                    PieceArrived piece
                        | piecePeer piece == from && pieceEvidence piece == evidence ->
                            pure (Right (Right piece))
                    PieceRefused refusedFrom refusedEvidence reason
                        | refusedFrom == from && refusedEvidence == evidence ->
                            pure (Right (Left reason))
                    _ -> waitPiece engine events authenticated from evidence (budget - pollMs)


noteEvent :: IORef (Set UUID) -> FetchEvent -> IO ()
noteEvent authenticated = \case
    AuthenticatedPeer peer ->
        atomicModifyIORef' authenticated (\known -> (Set.insert peer known, ()))
    _ -> pure ()


-- | 次の出来事を少しだけ待つ。hushway が諦めていれば、その理由を返す。
nextEvent :: Engine -> Chan FetchEvent -> Int -> IO (Either FetchError (Maybe FetchEvent))
nextEvent engine events waitMs = do
    stopped <- givenUp engine
    case stopped of
        Just stop -> pure (Left (FetchEngineUnavailable stop))
        Nothing -> Right <$> timeout (waitMs * 1000) (readChan events)


engineFailure :: Engine -> IO (Either FetchError a)
engineFailure engine =
    givenUp engine >>= \case
        Just stop -> pure (Left (FetchEngineUnavailable stop))
        Nothing -> pure (Left FetchTimedOut)


-- | 認証を待つ長さと、区切り一つを待つ長さ（ミリ秒）。
authWaitMs, chunkWaitMs, pollMs :: Int
authWaitMs = 30000
chunkWaitMs = 30000
pollMs = 200
