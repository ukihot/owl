{- | Manifest（設計書 9.4）：端末が「自分の正本はこの末端の集合である」とした目録。端末ごとに一つ、
@store/manifests/<peer-id>.owl@ に Envelope で包んで置き、書込のたびに置き換える。

* @seq@ は端末ごとに単調に増え、@previous@ は直前の Manifest の 'ManifestHash' で連鎖させる。
* @tips@ は Tx DAG の末端と 'TxDigest'。末端から親の 'TxDigest' をたどれば、すべての Tx が保護される。
* @.owl/state/manifest-seen.toml@ に、各端末について最後に受け入れた @seq@ を置き、巻き戻しを検出する（9.4.3）。

Envelope が署名と暗号化を担い、鍵の版は Envelope の見出しに記録される。組織・Epoch の欄は Phase 8。
-}
module Infrastructure.Store.Manifest
    ( Manifest (..)
    , manifestFormat
    , manifestPath
    , seenFile
    , encodeManifest
    , loadManifest
    , saveManifest
    , sealManifest
    , hashOf
    , loadSeen
    , saveSeen
    , manifestAnnouncement
    )
where

import Control.Exception (IOException, try)
import Data.Aeson (Value, object, (.:), (.=))
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Crypto.Hash qualified as Hash
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteArray qualified as BA
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Data.UUID.Types qualified as UUID
import Toml qualified

import Domain.Book (BookId)
import Domain.Shared.Digest (ManifestHash, TxDigest, sha256)
import Domain.Shared.Id (Id, Kind (KTx))
import Infrastructure.Codec (Stored (..), canonicalJson, parseStored, version)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.Layout
    ( StoreError (..)
    , manifestsDir
    , readStrict
    , stateDir
    , writeDurably
    )
import Infrastructure.Store.Object (decodeObject, encodeObject)


data Manifest = Manifest
    { manifestPeer :: UUID
    , manifestSeq :: Word64
    , manifestPrevious :: Maybe ManifestHash
    , manifestTips :: Map (Id 'KTx) TxDigest
    , manifestTxCount :: Int
    -- ^ 末端から到達できる Tx の数（読込時の照合に使う）
    , manifestCreatedAt :: UTCTime
    -- ^ 端末の時計による。順序の根拠にしない
    }
    deriving stock (Eq, Show)


manifestFormat :: Int
manifestFormat = 1


manifestPath :: FilePath -> UUID -> FilePath
manifestPath root peer = manifestsDir root </> (UUID.toString peer <> ".owl")


seenFile :: FilePath -> FilePath
seenFile root = stateDir root </> "manifest-seen.toml"


-- | 正規化する body。帳簿の ID も含める（別の帳簿の Manifest と取り違えない）。
encodeManifest :: BookId -> Manifest -> Value
encodeManifest book m =
    object
        [ "format" .= manifestFormat
        , "repository" .= toStored book
        , "peer" .= toStored (manifestPeer m)
        , "epoch" .= (1 :: Int)
        , "seq" .= manifestSeq m
        , "previous" .= maybe Aeson.Null toStored (manifestPrevious m)
        , "tips"
            .= [object ["tx" .= toStored t, "digest" .= toStored d] | (t, d) <- Map.toAscList (manifestTips m)]
        , "txCount" .= manifestTxCount m
        , "createdAt" .= toStored (manifestCreatedAt m)
        ]


decodeManifest :: BookId -> Value -> Either String Manifest
decodeManifest book = Aeson.parseEither $ Aeson.withObject "Manifest" \o -> do
    version "Manifest の形式" manifestFormat =<< o .: "format"
    owner <- field o "repository"
    if owner /= book
        then fail "他の帳簿の Manifest"
        else
            Manifest
                <$> field o "peer"
                <*> o .: "seq"
                <*> (o .: "previous" >>= \case Aeson.Null -> pure Nothing; v -> Just <$> stored v)
                <*> (Map.fromList <$> (o .: "tips" >>= traverse tipOf))
                <*> o .: "txCount"
                <*> field o "createdAt"
    where
        stored :: Stored a => Value -> Aeson.Parser a
        stored = either fail pure . parseStored
        field o k = o .: k >>= stored
        tipOf = Aeson.withObject "tip" \o -> (,) <$> field o "tx" <*> field o "digest"


{- | 端末の最新の Manifest と、その 'ManifestHash'。まだなければ 'Nothing'。
読めない・他の帳簿のもの・他の端末のものは 'Unreadable'。
-}
loadManifest
    :: KeyStore -> FilePath -> BookId -> UUID -> IO (Either StoreError (Maybe (Manifest, ManifestHash)))
loadManifest keys root book peer = do
    exists <- doesFileExist file
    if not exists
        then pure (Right Nothing)
        else do
            bytes <- readStrict file
            decoded <- decodeObject keys peer book Nothing bytes
            pure case decoded of
                Left reason -> Left (Unreadable file reason)
                Right ("Manifest", body) -> case decodeManifest book body of
                    Left reason -> Left (Unreadable file reason)
                    Right m
                        | manifestPeer m /= peer -> Left (Unreadable file "他の端末の Manifest")
                        | otherwise -> Right (Just (m, hashOf book m))
                Right (kind, _) -> Left (Unreadable file ("Manifest でない：" <> T.unpack kind))
    where
        file = manifestPath root peer


-- | 置き換える（一時ファイル・ディスクへの同期・名前の変更）。@objectId@ は新しい UUIDv7。
saveManifest :: KeyStore -> FilePath -> BookId -> UUID -> Manifest -> IO ManifestHash
saveManifest keys root book objectId m = do
    bytes <- sealManifest keys book objectId m >>= either fail pure
    writeDurably
        root
        True
        (manifestPath root (manifestPeer m))
        bytes
    pure (hashOf book m)


sealManifest :: KeyStore -> BookId -> UUID -> Manifest -> IO (Either String LBS.ByteString)
sealManifest keys book objectId m = encodeObject keys (manifestPeer m) objectId book "Manifest" (encodeManifest book m)


hashOf :: BookId -> Manifest -> ManifestHash
hashOf book = sha256 . LBS.toStrict . canonicalJson . encodeManifest book


{- | 各端末について最後に受け入れた @seq@。ファイルがなければ空。あるのに読めなければ 'Nothing'
（巻き戻しを検出できないことを知らせる。正本には影響しない。9.1.2）。
-}
loadSeen :: FilePath -> IO (Maybe (Map UUID Word64))
loadSeen root = do
    exists <- doesFileExist (seenFile root)
    bytes <- try @IOException (readStrict (seenFile root))
    pure case TE.decodeUtf8' <$> bytes of
        _ | not exists -> Just Map.empty
        Right (Right t)
            | Toml.Success _ table <- Toml.decode t
            , Just seen <- traverse (\(k, n) -> (,n) <$> UUID.fromText k) (Map.toList (table :: Map Text Word64)) ->
                Just (Map.fromList seen)
        _ -> Nothing


saveSeen :: FilePath -> Map UUID Word64 -> IO ()
saveSeen root seen =
    writeDurably root True (seenFile root) . TLE.encodeUtf8 . TL.fromStrict . T.unlines $
        "# 各端末について最後に受け入れた Manifest の番号（設計書 9.4.3）。端末ローカル。"
            : ["\"" <> UUID.toText p <> "\" = " <> T.show n | (p, n) <- Map.toAscList seen]


{- | 他の端末に告知する帳簿の要約（9.9.1）：自端末の Manifest の @seq@ と、Manifest のファイルの SHA-256。
Manifest がまだなければ 'Nothing'。
-}
manifestAnnouncement :: KeyStore -> FilePath -> UUID -> IO (Maybe (Word64, ByteString))
manifestAnnouncement keys root peer =
    loadIdentity root >>= \case
        Right (Just book) ->
            loadManifest keys root book peer >>= \case
                Right (Just (m, _)) ->
                    Just . (manifestSeq m,) . BA.convert . Hash.hashWith Hash.SHA256
                        <$> readStrict (manifestPath root peer)
                _ -> pure Nothing
        _ -> pure Nothing
