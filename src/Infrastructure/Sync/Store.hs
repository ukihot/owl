{- | 同期で受け取ったオブジェクトの Quarantine・検証・正本への昇格（設計書 9.11.3・9.11.4・9.11.6）。

受信した暗号化オブジェクトはまず @.owl/quarantine/@ に置き、Haskell が
形式・帳簿・復号・正規化・署名・Membership・スキーマ・Tx DAG・ドメインを検証してから
正本（@store/objects/@）へ移す。失敗したものは理由とともに残し、正本には入れない。
親や Membership の Tx がまだ届いていないものは待ち、届いたときに再び検証する。
-}
module Infrastructure.Sync.Store
    ( QuarantineReason (..)
    , Quarantined (..)
    , Promotion (..)
    , quarantineDir
    , attestationsDir
    , receiveObject
    , promoteQuarantine
    , listQuarantine
    , discardQuarantine
    , syncInventory
    , syncObjectBytes
    , ownManifestBytes
    , receiveManifest
    , mergeIfPossible
    , syncConflicts
    , resolveConflict
    , attestationFor
    )
where

import Control.Monad (filterM, foldM, forM, forM_, unless, when)
import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Value, object, (.:), (.=))
import Data.ByteString (ByteString)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.LocalTime (utc)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Directory
    ( doesDirectoryExist
    , doesFileExist
    , listDirectory
    , removeFile
    )
import System.FilePath (dropExtension, takeExtension, takeFileName, (</>))

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as AesonTypes
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Env (CommandEnv (..), mkIdSupply)
import Application.Command.Merge
    ( ConflictReport
    , MergeError (..)
    , Merged (..)
    , conflictReport
    , mergeBranchesWithDigests
    , resolveBranches
    )
import Domain.Actor (policyAt)
import Domain.Actor.Approval (ActorClaim (..))
import Domain.Book
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( Member
    , Permission (..)
    , hasPermissionAt
    , memberSigningKey
    , memberSigningKeyBytes
    , membershipEpoch
    , membershipOrganization
    , validAt
    )
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (sha256)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.ActorValidation
    ( ActorValidationError (..)
    , validateActorTx
    )
import Infrastructure.Codec
    ( Stored (..)
    , TxBody (..)
    , canonicalJson
    , decodeTxBody
    , encodeTxBody
    , encodeTxBodyWithProofs
    , parseStored
    )
import Infrastructure.Crypto (verifyBody)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.IdGen (generateId, newIdSupply)
import Infrastructure.Store.KeyEnvelope
    ( KeyEnvelope (..)
    , decodeKeyEnvelope
    , envelopeBody
    )
import Infrastructure.Store.Layout
    ( StoreError (..)
    , guarded
    , localDir
    , readStrict
    , storeDir
    , withLock
    , writeDurably
    )
import Infrastructure.Store.Manifest
    ( Manifest (..)
    , loadManifest
    , loadSeen
    , manifestPath
    , saveSeen
    , sealManifest
    )
import Infrastructure.Store.Object (decodeObject, encodeObject, objectFiles, objectPath)
import Infrastructure.Store.Tx
    ( StoredBook (..)
    , StoredTx (..)
    , loadBook
    , storedHistory
    , storedTips
    )

import Domain.Actor.Registry qualified as ActorRegistry


-- | Quarantine の検証の失敗・待機の理由（9.11.6）。
data QuarantineReason
    = Malformed
    | UnsupportedVersion
    | ForeignRepository
    | Undecryptable
    | AwaitingKey
    | NonCanonical
    | InvalidSignature
    | RevokedPeer
    | Unauthorized
    | SchemaViolation
    | DagViolation
    | EquivocationReason
    | DomainViolation
    | DanglingReference
    | AwaitingParent
    | AwaitingMembership
    | -- | 承認の証拠が不正（6.25.4）
      ApprovalInvalid
    | -- | サインインのセッションが不正（6.25.3）
      SessionInvalid
    | -- | 所有の証明が欠けている・不正・余分（AU12）
      CredentialProofInvalid
    | -- | 承認必須の操作に承認がない（AU5）
      ApprovalRequired
    deriving stock (Eq, Show)


data Quarantined = Quarantined {
    quarantinedObject :: UUID
    , quarantinedFrom :: Maybe UUID
    , quarantinedReason :: Maybe QuarantineReason
    , quarantinedAt :: Maybe UTCTime
    }
    deriving stock (Eq, Show)


-- | 昇格の結果。件数と、競合で統合できなかった理由。
data Promotion = Promotion {
    promotedCount :: Int
    , promotionWaiting :: Int
    , promotionRejected :: Int
    , promotionConflict :: Maybe MergeError
    }
    deriving stock (Eq, Show)


quarantineDir, attestationsDir :: FilePath -> FilePath
quarantineDir root = localDir root </> "quarantine"
attestationsDir root = storeDir root </> "attestations"


quarantinePath :: FilePath -> UUID -> FilePath
quarantinePath root objectId = quarantineDir root </> (UUID.toString objectId <> ".owl")


quarantineMetaPath :: FilePath -> UUID -> FilePath
quarantineMetaPath root objectId = quarantineDir root </> (UUID.toString objectId <> ".json")


attestationPath :: FilePath -> UUID -> FilePath
attestationPath root objectId = attestationsDir root </> (UUID.toString objectId <> ".owl")


maxObjectBytes :: Int
maxObjectBytes = 16 * 1024 * 1024


{- | 受け取ったオブジェクトを Quarantine に置いて検証・昇格する。
既に正本・Quarantine にあるものは重複として捨てる（FR-SYN-006）。
-}
receiveObject
    :: KeyStore -> FilePath -> UUID -> UUID -> UUID -> ByteString -> IO (Either StoreError Promotion)
receiveObject keys root peer from objectId bytes
    | BS.length bytes > maxObjectBytes =
        pure (Right (Promotion 0 0 1 Nothing))
    | otherwise = do
        known <- syncInventory root
        if objectId `elem` known
            then do
                existing <- existingBytes root objectId
                if existing == Just bytes
                    then pure (Right (Promotion 0 0 0 Nothing))
                    else do
                        Id evidenceId <- generateId
                        storeQuarantined root from evidenceId bytes (Just EquivocationReason)
                        pure (Right (Promotion 0 0 1 Nothing))
            else do
                storeQuarantined root from objectId bytes Nothing
                promoteQuarantine keys root peer
    where
        existingBytes r oid = do
            promoted <- syncObjectBytes r oid
            case promoted of
                Just b -> pure (Just b)
                Nothing -> do
                    let
                        file = quarantinePath r oid
                    exists <- doesFileExist file
                    if exists then Just <$> readStrict file else pure Nothing


storeQuarantined :: FilePath -> UUID -> UUID -> ByteString -> Maybe QuarantineReason -> IO ()
storeQuarantined root from objectId bytes reason = do
    now <- getCurrentTime
    writeDurably root True (quarantinePath root objectId) (LBS.fromStrict bytes)
    writeMeta root (Quarantined objectId (Just from) reason (Just now))


writeMeta :: FilePath -> Quarantined -> IO ()
writeMeta root q =
    writeDurably root True (quarantineMetaPath root (quarantinedObject q))
        $ Aeson.encode
        $ object
            [ "object" .= quarantinedObject q
            , "from" .= quarantinedFrom q
            , "reason" .= fmap show (quarantinedReason q)
            , "at" .= quarantinedAt q
            ]


listQuarantine :: FilePath -> IO [Quarantined]
listQuarantine root = do
    exists <- doesDirectoryExist (quarantineDir root)
    if not exists
        then pure []
        else do
            files <- listDirectory (quarantineDir root)
            let
                ids =
                    sort
                        [ objectId
                        | file <- files
                        , takeExtension file == ".owl"
                        , Just objectId <- [UUID.fromString (dropExtension (takeFileName file))]
                        ]
            forM ids \objectId -> do
                meta <- readMeta root objectId
                pure (fromMaybe (Quarantined objectId Nothing Nothing Nothing) meta)


readMeta :: FilePath -> UUID -> IO (Maybe Quarantined)
readMeta root objectId = do
    exists <- doesFileExist (quarantineMetaPath root objectId)
    if not exists
        then pure Nothing
        else do
            bytes <- readStrict (quarantineMetaPath root objectId)
            pure case Aeson.eitherDecodeStrict bytes of
                Left _ -> Nothing
                Right value -> AesonTypes.parseMaybe parseMeta value
    where
        parseMeta = Aeson.withObject "quarantine" \o ->
            Quarantined
                <$> o .: "object"
                <*> o .: "from"
                <*> (fmap (>>= readReason) (o .: "reason"))
                <*> o .: "at"
        readReason text = lookup text [(show r, r) | r <- allReasons]
        allReasons =
            [ Malformed
            , UnsupportedVersion
            , ForeignRepository
            , Undecryptable
            , AwaitingKey
            , NonCanonical
            , InvalidSignature
            , RevokedPeer
            , Unauthorized
            , SchemaViolation
            , DagViolation
            , EquivocationReason
            , DomainViolation
            , DanglingReference
            , AwaitingParent
            , AwaitingMembership
            ]


-- | Quarantine の項目を捨てる。Equivocation の証拠は、明示的に強制しない限り残す（9.11.6）。
discardQuarantine :: FilePath -> UUID -> Bool -> IO Bool
discardQuarantine root objectId force = do
    items <- listQuarantine root
    case filter ((== objectId) . quarantinedObject) items of
        [] -> pure False
        q : _
            | quarantinedReason q == Just EquivocationReason && not force -> pure False
            | otherwise -> do
                removeIfExists (quarantinePath root objectId)
                removeIfExists (quarantineMetaPath root objectId)
                pure True
    where
        removeIfExists file = do
            exists <- doesFileExist file
            when exists (removeFile file)


-- | Anti-Entropy の照合対象：正本・Attestation・Quarantine のオブジェクト ID（9.11.3）。
syncInventory :: FilePath -> IO [UUID]
syncInventory root = do
    objects <- objectFiles root
    attestations <- dirIds (attestationsDir root)
    quarantined <- map quarantinedObject <$> listQuarantine root
    pure
        (sort (Set.toList (Set.fromList ([i | (Just i, _) <- objects] <> attestations <> quarantined))))
    where
        dirIds dir = do
            exists <- doesDirectoryExist dir
            if not exists
                then pure []
                else do
                    files <- listDirectory dir
                    pure
                        [ objectId
                        | file <- files
                        , takeExtension file == ".owl"
                        , Just objectId <- [UUID.fromString (dropExtension (takeFileName file))]
                        ]


-- | 転送のために暗号化オブジェクトのバイト列を読む（中身は解釈しない）。
syncObjectBytes :: FilePath -> UUID -> IO (Maybe ByteString)
syncObjectBytes root objectId = do
    let
        candidates = [objectPath root objectId, attestationPath root objectId]
    existing <- filterM doesFileExist candidates
    case existing of
        file : _ -> Just <$> readStrict file
        [] -> pure Nothing


ownManifestBytes :: KeyStore -> FilePath -> UUID -> IO (Maybe (Word64, ByteString))
ownManifestBytes keys root peer = do
    loaded <- loadBook keys root peer
    case loaded of
        Right stored
            | Just _book <- storedBookId stored
            , Just (manifest, _) <- storedManifest stored -> do
                bytes <- readStrict (manifestPath root peer)
                pure (Just (manifestSeq manifest, bytes))
            | otherwise -> pure Nothing
        Left _ -> pure Nothing


{- | 他の端末の Manifest を受け取る。署名・Membership・巻き戻し（9.4.3）を確かめてから保存し、
受け入れた seq を記録する。同じ seq で内容が違うものは Equivocation として拒否する。
-}
receiveManifest
    :: KeyStore -> FilePath -> UUID -> UUID -> ByteString -> IO (Either StoreError Bool)
receiveManifest keys root peer from bytes = guarded $ withLock root peer do
    loaded <- loadBook keys root peer
    case loaded of
        Left e -> pure (Left e)
        Right stored -> case storedBookId stored of
            Nothing -> pure (Right False)
            Just book -> do
                -- 一時的に相手の Manifest として読める形で検証する
                let
                    file = manifestPath root from
                existing <- doesFileExist file
                previousBytes <- if existing then Just <$> readStrict file else pure Nothing
                writeDurably root True file (LBS.fromStrict bytes)
                checked <- loadManifest keys root book from
                case checked of
                    Right (Just (manifest, _))
                        | manifestPeer manifest == from
                        , memberValid stored from (manifestEpoch manifest) -> do
                            seen <- fromMaybe Map.empty <$> loadSeen root
                            let
                                known = Map.findWithDefault 0 from seen
                            if manifestSeq manifest < known
                                || (manifestSeq manifest == known && previousBytes /= Just bytes && isJust previousBytes)
                                then do
                                    restore file previousBytes
                                    pure (Right False)
                                else do
                                    saveSeen root (Map.insert from (manifestSeq manifest) seen)
                                    pure (Right True)
                    _ -> do
                        restore file previousBytes
                        pure (Right False)
    where
        restore file = \case
            Just old -> writeDurably root True file (LBS.fromStrict old)
            Nothing -> do
                exists <- doesFileExist file
                when exists (removeFile file)


memberValid :: StoredBook -> UUID -> Epoch -> Bool
memberValid stored peer epoch =
    membershipOrganization (bookMembership (storedState stored)) == Nothing
        || isJust (validAt (Id peer) epoch (bookMembership (storedState stored)))


-- * 昇格


data Candidate = Candidate {
    candidateObject :: UUID
    , candidateBytes :: ByteString
    , candidateKind :: CandidateKind
    }


data CandidateKind
    = CandidateTx StoredTx
    | CandidateKeyEnvelope KeyEnvelope
    | CandidateAttestation Value
    | CandidateDuplicate
    deriving stock (Eq, Show)


{- | Quarantine のすべてを検証し、合格したものを親から順に正本へ移す。
その後、分岐があれば統合を判断する（9.11.4）。
-}
promoteQuarantine :: KeyStore -> FilePath -> UUID -> IO (Either StoreError Promotion)
promoteQuarantine keys root peer = guarded $ withLock root peer do
    loaded <- loadBook keys root peer
    case loaded of
        Left e -> pure (Left e)
        Right stored -> case storedBookId stored of
            Nothing -> pure (Right (Promotion 0 0 0 Nothing))
            Just book -> do
                items <- listQuarantine root
                classified <- forM items \q ->
                    if quarantinedReason q == Just EquivocationReason
                        then pure (Left EquivocationReason)
                        else classify keys root peer book stored q
                let
                    ready = [c | Right c <- classified]
                    rejected = [(q, r) | (q, Left r) <- zip items classified, not (waiting r)]
                    waitingItems = [(q, r) | (q, Left r) <- zip items classified, waiting r]
                forM_ (rejected <> waitingItems) \(q, reason) ->
                    writeMeta root q {quarantinedReason = Just reason}
                (promoted, stillWaiting, domainRejected) <- promoteReady keys root peer book stored ready
                forM_ (domainRejected <> [(c, AwaitingParent) | c <- stillWaiting]) \(c, reason) ->
                    case filter ((== candidateObject c) . quarantinedObject) items of
                        q : _ -> writeMeta root q {quarantinedReason = Just reason}
                        [] -> pure ()
                conflict <-
                    if promoted > 0
                        then mergeLocked keys root peer
                        else pure Nothing
                pure
                    ( Right
                        Promotion {
                            promotedCount = promoted
                            , promotionWaiting = length waitingItems + length stillWaiting
                            , promotionRejected = length rejected + length domainRejected
                            , promotionConflict = conflict
                            }
                    )
    where
        waiting = (`elem` [AwaitingParent, AwaitingKey, AwaitingMembership])


classify
    :: KeyStore
    -> FilePath
    -> UUID
    -> BookId
    -> StoredBook
    -> Quarantined
    -> IO (Either QuarantineReason Candidate)
classify keys root peer book stored q = do
    bytes <- readStrict (quarantinePath root (quarantinedObject q))
    case Aeson.eitherDecodeStrict bytes of
        Right value
            | Right envelope <- decodeKeyEnvelope value ->
                pure (classifyKeyEnvelope stored book q bytes envelope)
        _ -> classifyEnvelope keys peer book stored q bytes


classifyKeyEnvelope
    :: StoredBook
    -> BookId
    -> Quarantined
    -> ByteString
    -> KeyEnvelope
    -> Either QuarantineReason Candidate
classifyKeyEnvelope stored (Id repository) q bytes envelope
    | envelopeRepository envelope /= repository = Left ForeignRepository
    | Just org <- membershipOrganization membership
    , envelopeOrganization envelope /= org =
        Left ForeignRepository
    | otherwise = case validAt (envelopeWrapper envelope) (envelopeEpoch envelope) membership of
        Nothing
            | envelopeEpoch envelope > membershipEpoch membership -> Left AwaitingMembership
            | otherwise -> Left RevokedPeer
        Just member
            | verifyKeyEnvelope member envelope ->
                Right (Candidate (quarantinedObject q) bytes (CandidateKeyEnvelope envelope))
            | otherwise -> Left InvalidSignature
    where
        membership = bookMembership (storedState stored)


verifyKeyEnvelope :: Member -> KeyEnvelope -> Bool
verifyKeyEnvelope member envelope = case Ed.publicKey (memberSigningKeyBytes (memberSigningKey member)) of
    CryptoPassed public -> verifyBody public "KeyEnvelope" (envelopeBody envelope) (envelopeSignature envelope) == Right ()
    CryptoFailed _ -> False


classifyEnvelope
    :: KeyStore
    -> UUID
    -> BookId
    -> StoredBook
    -> Quarantined
    -> ByteString
    -> IO (Either QuarantineReason Candidate)
classifyEnvelope keys peer book stored q bytes = do
    decoded <- decodeObject keys peer book (Just (quarantinedObject q)) bytes
    pure case decoded of
        Left reason -> Left (reasonOf reason)
        Right ("Tx", body) -> classifyTx stored q bytes body
        Right ("Attestation", body) -> classifyAttestation stored q bytes body
        Right _ -> Left SchemaViolation
    where
        reasonOf reason
            | "帳簿またはオブジェクト" `T.isInfixOf` T.pack reason = ForeignRepository
            | "署名" `T.isInfixOf` T.pack reason = InvalidSignature
            | "鍵がこの端末に登録されていない" `T.isInfixOf` T.pack reason = AwaitingKey
            | "新しい" `T.isInfixOf` T.pack reason = UnsupportedVersion
            | "非正規" `T.isInfixOf` T.pack reason = NonCanonical
            | otherwise = Malformed


classifyTx
    :: StoredBook -> Quarantined -> ByteString -> Value -> Either QuarantineReason Candidate
classifyTx stored q bytes body = case decodeTxBody body of
    Left _ -> Left SchemaViolation
    Right tx
        | txBook header /= bookIdOf stored -> Left ForeignRepository
        | not canonical -> Left NonCanonical
        | Just existing <- Map.lookup (txId header) (storedTxs stored)
        , stxDigest existing /= digest ->
            Left EquivocationReason
        | isJust (Map.lookup (txId header) (storedTxs stored)) ->
            Right (Candidate (quarantinedObject q) bytes CandidateDuplicate)
        | otherwise -> case membershipCheck stored tx of
            Just reason -> Left reason
            Nothing ->
                Right
                    ( Candidate
                        (quarantinedObject q)
                        bytes
                        (CandidateTx (StoredTx tx digest (quarantinedObject q)))
                    )
        where
            header = bodyHeader tx
            digest = sha256 (LBS.toStrict (canonicalJson body))
            canonical = case encodeTxBodyWithProofs
                (`Map.lookup` bodyParents tx)
                (bodyPeer tx)
                (bodyEpoch tx)
                header
                (bodyEvents tx)
                (bodyCredentialProofs tx) of
                Right encoded -> encoded == body
                Left _ -> False
    where
        bookIdOf s = fromMaybe (Id UUID.nil) (storedBookId s)


classifyAttestation
    :: StoredBook -> Quarantined -> ByteString -> Value -> Either QuarantineReason Candidate
classifyAttestation stored q bytes body =
    case parseAttestation body of
        Nothing -> Left SchemaViolation
        Just (author, epoch, _mergeTx)
            | author == UUID.nil -> Left InvalidSignature
            | otherwise -> case memberCheck stored author epoch of
                Just reason -> Left reason
                Nothing -> Right (Candidate (quarantinedObject q) bytes (CandidateAttestation body))


parseAttestation :: Value -> Maybe (UUID, Epoch, Id 'KTx)
parseAttestation value = AesonTypes.parseMaybe parser value
    where
        parser = Aeson.withObject "Attestation" \o -> do
            author <- o .: "peer" >>= stored'
            epoch <- o .: "epoch" >>= stored'
            mergeTx <- o .: "mergeTx" >>= stored'
            pure (author, epoch, mergeTx)
        stored' :: Stored a => Value -> AesonTypes.Parser a
        stored' = either fail pure . parseStored


memberCheck :: StoredBook -> UUID -> Epoch -> Maybe QuarantineReason
memberCheck stored author epoch
    | membershipOrganization membership == Nothing = Nothing
    | epoch > membershipEpoch membership = Just AwaitingMembership
    | isJust (validAt (Id author) epoch membership) = Nothing
    | otherwise = Just RevokedPeer
    where
        membership = bookMembership (storedState stored)


membershipCheck :: StoredBook -> TxBody -> Maybe QuarantineReason
membershipCheck stored tx = case txLink (bodyHeader tx) of
    Merges _ _ -> Nothing
    _ -> case memberCheck stored (bodyPeer tx) (bodyEpoch tx) of
        Just reason -> Just reason
        Nothing
            | membershipOrganization membership /= Nothing
            , not (hasPermissionAt (Id (bodyPeer tx)) required (bodyEpoch tx) membership) ->
                Just Unauthorized
            | otherwise -> Nothing
    where
        membership = bookMembership (storedState stored)
        required
            | isMembershipOnly tx = ManageMembership
            | otherwise = WriteAccounting
        isMembershipOnly t =
            not (null (bodyEvents t))
                && all (\case MembershipEvent _ -> True; _ -> False) (bodyEvents t)


{- | 親がそろったものから順に昇格する。検証に落ちたものは理由を、親待ちのものはそのまま返す。
同じ Tx の重複は書かずに捨て、同じ Tx ID で内容が違うものは Equivocation として残す（9.3.4）。
-}
promoteReady
    :: KeyStore
    -> FilePath
    -> UUID
    -> BookId
    -> StoredBook
    -> [Candidate]
    -> IO (Int, [Candidate], [(Candidate, QuarantineReason)])
promoteReady keys root peer book stored candidates = do
    let
        known = Map.keysSet (storedTxs stored)
        (ordered, waiting) = orderCandidates known candidates
    -- 先に判定した候補の結果が後の候補（子・重複）の判定に効くので、順に判定する
    results <- foldM step [] ordered
    let
        accepted = [c | (c, Right _) <- results]
        toWrite = [c | (c, Right True) <- results]
        rejected = [(c, r) | (c, Left r) <- results, r /= AwaitingParent]
        stillWaiting = waiting <> [c | (c, Left AwaitingParent) <- results]
    unless (null toWrite) (writePromoted keys root peer book stored toWrite)
    forM_ accepted \c -> do
        removeFile (quarantinePath root (candidateObject c))
        exists <- doesFileExist (quarantineMetaPath root (candidateObject c))
        when exists (removeFile (quarantineMetaPath root (candidateObject c)))
    pure (length [c | c <- toWrite, notDuplicate c], stillWaiting, rejected)
    where
        -- done は逆順に積む（判定は先行候補の集合だけを見るので順序は効かない）
        step done candidate = (: done) <$> tryPromote stored done candidate
        notDuplicate c = case candidateKind c of CandidateDuplicate -> False; _ -> True


orderCandidates :: Set (Id 'KTx) -> [Candidate] -> ([Candidate], [Candidate])
orderCandidates known candidates = go known [] candidates
    where
        go _ done [] = (reverse done, [])
        go available done remaining =
            case filter (ready available) remaining of
                [] -> (reverse done, remaining)
                next : _ ->
                    go
                        (available <> candidateTxIds next)
                        (next : done)
                        (filter ((/= candidateObject next) . candidateObject) remaining)
        ready available c = case candidateKind c of
            CandidateTx tx -> all (`Set.member` available) (Map.keys (bodyParents (stxBody tx)))
            _ -> True
        candidateTxIds c = case candidateKind c of
            CandidateTx tx -> Set.singleton (txId (bodyHeader (stxBody tx)))
            _ -> Set.empty


{- | 候補一つの判定。'Right' 'True' は正本に書くもの、'Right' 'False' は重複として捨てるもの。
親の 'TxDigest' が正本・先行候補と合わなければ 'DagViolation'（9.11.6）。
親の候補が昇格しなかった子は、親が届くまで 'AwaitingParent' で待つ。
-}
tryPromote
    :: StoredBook
    -> [(Candidate, Either QuarantineReason Bool)]
    -> Candidate
    -> IO (Candidate, Either QuarantineReason Bool)
tryPromote stored prior candidate = pure (candidate, verdict)
    where
        verdict = case candidateKind candidate of
            CandidateTx tx
                | Just existing <- Map.lookup txId' knownDigests
                , existing /= stxDigest tx ->
                    Left EquivocationReason
                | Map.member txId' knownDigests ->
                    Right False
                | any parentRejected (Map.keys (bodyParents (stxBody tx))) ->
                    Left AwaitingParent
                | any parentDigestMismatch (Map.toList (bodyParents (stxBody tx))) ->
                    Left DagViolation
                | otherwise -> True <$ domainCheck stored acceptedPrior candidate
                where
                    txId' = txId (bodyHeader (stxBody tx))
            _ -> Right True
        knownDigests =
            Map.map stxDigest (storedTxs stored)
                <> Map.fromList
                    [ (txId (bodyHeader (stxBody tx)), stxDigest tx)
                    | (c, Right _) <- prior
                    , CandidateTx tx <- [candidateKind c]
                    ]
        acceptedPrior = [c | (c, Right _) <- prior]
        rejectedTxIds =
            Set.fromList
                [ txId (bodyHeader (stxBody tx))
                | (c, Left _) <- prior
                , CandidateTx tx <- [candidateKind c]
                ]
        parentRejected parent =
            parent `Set.member` rejectedTxIds && parent `Map.notMember` knownDigests
        parentDigestMismatch (parent, claimed) =
            maybe False (/= claimed) (Map.lookup parent knownDigests)


domainCheck :: StoredBook -> [Candidate] -> Candidate -> Either QuarantineReason ()
domainCheck stored prior candidate
    | not mergeValid = Left DagViolation
    | Just reason <- actorCheck = Left reason
    | otherwise =
        case linearize (map fst history) of
            Left _ -> Left DagViolation
            Right lineage -> case replayHistory (orderedHistory lineage) of
                Right _ -> Right ()
                Left _
                    | isDiverged lineage -> Right ()
                    | otherwise -> Left DomainViolation
    where
        mergeValid = case candidateKind candidate of
            CandidateTx tx
                | Merges parents _ <- txLink (bodyHeader (stxBody tx)) ->
                    bodyPeer (stxBody tx) == UUID.nil
                        && bodyEpoch (stxBody tx) == Epoch 1
                        && null (bodyEvents (stxBody tx))
                        && case mergeBranchesWithDigests (head' parents) digests priorHistory of
                            Right merged -> mergedTx merged == bodyHeader (stxBody tx)
                            Left _ -> False
            _ -> True
        head' (x :| _) = x
        priorHistory =
            storedHistory stored
                <> [ (bodyHeader (stxBody tx), bodyEvents (stxBody tx))
                   | c <- prior
                   , CandidateTx tx <- [candidateKind c]
                   ]
        digests =
            Map.map stxDigest (storedTxs stored)
                <> Map.fromList
                    [ (txId (bodyHeader (stxBody tx)), stxDigest tx)
                    | c <- prior
                    , CandidateTx tx <- [candidateKind c]
                    ]
        upto = prior <> [candidate]
        history =
            storedHistory stored
                <> [ (bodyHeader (stxBody tx), bodyEvents (stxBody tx))
                   | c <- upto
                   , CandidateTx tx <- [candidateKind c]
                   ]
        orderedHistory lineage =
            [ (h, Map.findWithDefault [] (txId h) eventsOf)
            | h <- lineageOrder lineage
            ]
            where
                eventsOf = Map.fromList [(txId h, es) | (h, es) <- history]
        -- 本人確認の段（9.11.6）：祖先（親からたどれる Tx）だけを再生した
        -- 登録簿で、主体・承認・所有の証明・権限を確かめる。
        -- 分岐のドメイン誤りの許容で、承認の不正を通さない。
        actorCheck = case candidateKind candidate of
            CandidateTx tx -> case linearize (map fst history) of
                Left _ -> Just DagViolation
                Right lineage ->
                    let
                        ancestorIds = closure (Map.keys (bodyParents (stxBody tx)))
                        ancestorHistory =
                            [ (h, es)
                            | (h, es) <- orderedHistory lineage
                            , txId h `Set.member` ancestorIds
                            ]
                    in
                        case replayHistory ancestorHistory of
                            Left _ -> Just DomainViolation
                            Right ancestor ->
                                case encodeTxBodyWithProofs
                                    (`Map.lookup` bodyParents (stxBody tx))
                                    (bodyPeer (stxBody tx))
                                    (bodyEpoch (stxBody tx))
                                    (bodyHeader (stxBody tx))
                                    (bodyEvents (stxBody tx))
                                    (bodyCredentialProofs (stxBody tx)) of
                                    Left _ -> Just NonCanonical
                                    Right value ->
                                        case validateActorTx ancestor value (stxBody tx) of
                                            Right () -> Nothing
                                            Left InvalidApproval -> Just ApprovalInvalid
                                            Left InvalidSession -> Just SessionInvalid
                                            Left InvalidCredentialProof ->
                                                Just CredentialProofInvalid
                                            Left MissingApproval -> Just ApprovalRequired
                                            Left (ActorRejected _) -> Just Unauthorized
            _ -> Nothing
            where
                closure = go Set.empty
                    where
                        go seen [] = seen
                        go seen (t : rest)
                            | t `Set.member` seen = go seen rest
                            | otherwise =
                                go
                                    (Set.insert t seen)
                                    (maybe [] (txParents . txLink . fst) (Map.lookup t byId) <> rest)
                        byId = Map.fromList [(txId h, (h, es)) | (h, es) <- history]


writePromoted :: KeyStore -> FilePath -> UUID -> BookId -> StoredBook -> [Candidate] -> IO ()
writePromoted keys root peer book stored promoted = do
    forM_ promoted \c -> case candidateKind c of
        CandidateDuplicate -> pure ()
        CandidateAttestation _ ->
            writeDurably
                root
                False
                (attestationPath root (candidateObject c))
                (LBS.fromStrict (candidateBytes c))
        _ ->
            writeDurably root False (objectPath root (candidateObject c)) (LBS.fromStrict (candidateBytes c))
    let
        newTxs = [tx | c <- promoted, CandidateTx tx <- [candidateKind c]]
    unless (null newTxs) do
        now <- getCurrentTime
        ids <- newIdSupply
        let
            parents = Set.fromList (concatMap (Map.keys . bodyParents . stxBody) newTxs)
            tips =
                Map.fromList
                    ( [ (t, stxDigest s)
                      | t <- storedTips stored
                      , t `Set.notMember` parents
                      , Just s <- [Map.lookup t (storedTxs stored)]
                      ]
                        <> [ (txId (bodyHeader (stxBody tx)), stxDigest tx)
                           | tx <- newTxs
                           , txId (bodyHeader (stxBody tx)) `Set.notMember` parents
                           ]
                    )
            before = maybe 0 (manifestSeq . fst) (storedManifest stored)
            seen = storedSeen stored
            next = max before (Map.findWithDefault 0 peer seen) + 1
            manifest =
                Manifest
                    peer
                    (membershipEpoch (bookMembership (storedState stored)))
                    next
                    (snd <$> storedManifest stored)
                    tips
                    (Map.size (storedTxs stored) + length newTxs)
                    now
        sealed <- sealManifest keys book (ids 0) manifest >>= either fail pure
        writeDurably root True (manifestPath root peer) sealed
        saveSeen root (Map.insert peer next seen)


-- * 統合・競合・解決


-- | 分岐していれば統合を試みる。競合があれば理由を返し、分岐のままにする。
mergeIfPossible :: KeyStore -> FilePath -> UUID -> IO (Either StoreError (Maybe MergeError))
mergeIfPossible keys root peer = guarded $ withLock root peer (Right <$> mergeLocked keys root peer)


mergeLocked :: KeyStore -> FilePath -> UUID -> IO (Maybe MergeError)
mergeLocked keys root peer = do
    loaded <- loadBook keys root peer
    case loaded of
        Left _ -> pure Nothing
        Right stored
            | not (maybe False isDiverged (storedLineage stored)) -> pure Nothing
            | otherwise -> case storedTips stored of
                [] -> pure Nothing
                local : _ -> do
                    let
                        digests = Map.map stxDigest (storedTxs stored)
                    case mergeBranchesWithDigests local digests (storedHistory stored) of
                        Left reason -> pure (Just reason)
                        Right merged -> do
                            appendMerge keys root peer stored merged
                            pure Nothing


appendMerge :: KeyStore -> FilePath -> UUID -> StoredBook -> Merged -> IO ()
appendMerge keys root peer stored merged = do
    case storedBookId stored of
        Nothing -> pure ()
        Just book -> do
            let
                header = mergedTx merged
                digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
            case encodeTxBody digestOf UUID.nil (Epoch 1) header [] of
                Left _ -> pure ()
                Right body -> do
                    let
                        Id objectId = txId header
                    sealed <- encodeObject keys peer objectId book "Tx" body
                    case sealed of
                        Left _ -> pure ()
                        Right bytes -> do
                            writeDurably root False (objectPath root objectId) bytes
                            writeAttestation keys root peer book stored header
                            updateManifestAfterMerge keys root peer book stored header body


writeAttestation
    :: KeyStore -> FilePath -> UUID -> BookId -> StoredBook -> TxHeader -> IO ()
writeAttestation keys root peer book stored header = do
    Id objectId <- generateId
    now <- getCurrentTime
    let
        epoch = membershipEpoch (bookMembership (storedState stored))
        body =
            object
                [ "format" .= (1 :: Int)
                , "peer" .= toStored peer
                , "epoch" .= toStored epoch
                , "mergeTx" .= toStored (txId header)
                , "rule" .= ("owl-merge/1" :: Text)
                , "at" .= toStored now
                ]
    sealed <- encodeObject keys peer objectId book "Attestation" body
    case sealed of
        Right bytes -> writeDurably root False (attestationPath root objectId) bytes
        Left _ -> pure ()


-- | 自端末の Attestation があるか（統合 Tx の ID で引く）。
attestationFor :: KeyStore -> FilePath -> UUID -> Id 'KTx -> IO [UUID]
attestationFor keys root peer mergeTx = do
    loaded <- loadBook keys root peer
    case loaded of
        Right stored
            | Just book <- storedBookId stored -> do
                ids <- syncInventory root
                bodies <- forM ids \objectId -> do
                    bytes <- syncObjectBytes root objectId
                    case bytes of
                        Nothing -> pure Nothing
                        Just raw -> do
                            decoded <- decodeObject keys peer book (Just objectId) raw
                            pure case decoded of
                                Right ("Attestation", body)
                                    | Just (author, _, tx) <- parseAttestation body
                                    , tx == mergeTx ->
                                        Just author
                                _ -> Nothing
                pure (mapMaybe id bodies)
        _ -> pure []


updateManifestAfterMerge
    :: KeyStore -> FilePath -> UUID -> BookId -> StoredBook -> TxHeader -> Value -> IO ()
updateManifestAfterMerge keys root peer book stored header body = do
    now <- getCurrentTime
    ids <- newIdSupply
    let
        digest = sha256 (LBS.toStrict (canonicalJson body))
        before = maybe 0 (manifestSeq . fst) (storedManifest stored)
        next = max before (Map.findWithDefault 0 peer (storedSeen stored)) + 1
        manifest =
            Manifest
                peer
                (membershipEpoch (bookMembership (storedState stored)))
                next
                (snd <$> storedManifest stored)
                (Map.singleton (txId header) digest)
                (Map.size (storedTxs stored) + 1)
                now
    sealed <- sealManifest keys book (ids 0) manifest >>= either fail pure
    writeDurably root True (manifestPath root peer) sealed
    saveSeen root (Map.insert peer next (storedSeen stored))


syncConflicts
    :: KeyStore
    -> FilePath
    -> UUID
    -> IO (Either StoreError (Maybe (ConflictReport, [(Id 'KTx, UUID)])))
syncConflicts keys root peer = do
    loaded <- loadBook keys root peer
    pure case loaded of
        Left e -> Left e
        Right stored -> Right case conflictReport (storedHistory stored) of
            Left _ -> Nothing
            Right report ->
                Just
                    ( report
                    , [ (txId (bodyHeader (stxBody tx)), bodyPeer (stxBody tx))
                      | tx <- Map.elems (storedTxs stored)
                      ]
                    )


{- | 承認必須の方針で、承認済みの主体でない解決を拒否する（6.25.5）。

解決 Tx の承認の儀式は CLI が担う。ここでは承認なしの解決を
正本に書いて、読込で拒否される帳簿を作らない。
-}
approvalMissing :: StoredBook -> Actor -> Bool
approvalMissing stored actor = case bookActors (storedState stored) of
    Just registry ->
        policyAt (membershipEpoch (bookMembership (storedState stored))) registry
            == ActorRegistry.ApprovalRequired
            && case actor of
                User (Approved _ _) -> False
                _ -> True
    Nothing -> False


resolveConflict
    :: KeyStore
    -> FilePath
    -> UUID
    -> Actor
    -> Id 'KTx
    -> Text
    -> IO (Either StoreError (Either MergeError ()))
resolveConflict keys root peer actor keep reason = guarded $ withLock root peer do
    loaded <- loadBook keys root peer
    case loaded of
        Left e -> pure (Left e)
        Right stored -> case storedBookId stored of
            Nothing -> pure (Right (Left NothingToMerge))
            Just book -> do
                now <- getCurrentTime
                ids <- newIdSupply
                let
                    env =
                        CommandEnv {
                            envActor = actor
                            , envRecordedAt = now
                            , envBookZone = utc
                            , envIds = mkIdSupply ids
                            , envPeer = Id peer
                            , envFounder = Nothing
                            , envApproval = Nothing
                            , envCredentialProofs = []
                            , envProofAssertions = []
                            , envProofDigest = sha256 ""
                            , envDraft = False
                            }
                if approvalMissing stored actor
                    then pure (Right (Left ResolveApprovalRequired))
                    else case resolveBranches env keep reason (storedHistory stored) of
                        Left reason' -> pure (Right (Left reason'))
                        Right resolved -> do
                            appendResolution keys root peer book stored resolved
                            pure (Right (Right ()))


appendResolution
    :: KeyStore -> FilePath -> UUID -> BookId -> StoredBook -> Merged -> IO ()
appendResolution keys root peer book stored resolved = do
    let
        header = mergedTx resolved
        digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
        epoch = membershipEpoch (bookMembership (storedState stored))
    case encodeTxBody digestOf peer epoch header [] of
        Left _ -> pure ()
        Right body -> do
            Id objectId <- generateId
            sealed <- encodeObject keys peer objectId book "Tx" body
            case sealed of
                Left _ -> pure ()
                Right bytes -> do
                    writeDurably root False (objectPath root objectId) bytes
                    updateManifestAfterMerge keys root peer book stored header body
