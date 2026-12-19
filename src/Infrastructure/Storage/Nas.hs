{- | NAS（SMB・NFS）の Storage Provider（設計書 6.21.3・9.12.1、Phase 13 T13-02）。

OS がマウントした共有をローカルと同じアダプタで扱い、識別情報は
サーバー・共有名・方式から作る（マウントポイントからは作らない。ST6）。
マウント先が本当にその共有かは、登録時に置く識別マーカー
（@.owl-storage-id@、識別情報のハッシュだけ）で確かめる。
マウントされていないフォルダを勝手に作らない（空のローカルフォルダを
NAS と取り違えると、原本が消えたように見えるため）。
認証情報は OS のマウントに任せ、OWL は受け取らない・記録しない（ST1）。
-}
module Infrastructure.Storage.Nas
    ( NasProtocol (..)
    , nasInput
    , markerName
    , writeMarker
    , checkMarker
    )
where

import Control.Exception (IOException, try)
import Data.Char (isAlphaNum)
import Data.Text (Text)
import System.Directory (doesDirectoryExist, doesFileExist, renameFile)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Domain.Shared.Digest (ObjectHash, digestHex, frameFields, sha256Text)
import Infrastructure.Storage.Local (StorageError (..), mountedCapabilities, storageIO)
import Infrastructure.Store.Layout (syncFile)

import Domain.Storage qualified as S


data NasProtocol = Smb | Nfs
    deriving stock (Eq, Show)


protocolName :: NasProtocol -> Text
protocolName = \case
    Smb -> "smb"
    Nfs -> "nfs"


{- | サーバーと共有名から保存先の入力を作る。
認証情報らしいもの・パス区切りを含む名前は拒否する（ST1）。
-}
nasInput :: NasProtocol -> Text -> Text -> Either Text S.StorageInput
nasInput protocol server share
    | not (validName server) = Left "server is invalid"
    | not (validName share) = Left "share is invalid"
    | otherwise = case S.mkStorageIdentity token of
        Just identity ->
            Right (S.StorageInput S.NetworkFilesystem identity mountedCapabilities [])
        Nothing -> Left "identity is invalid"
    where
        token =
            digestHex
                ( sha256Text
                    ( frameFields
                        [ "owl/nas/1"
                        , protocolName protocol
                        , T.toLower (T.strip server)
                        , T.strip share
                        ]
                    )
                    :: ObjectHash
                )
        validName name =
            let
                trimmed = T.strip name
            in
                not (T.null trimmed)
                    && T.length trimmed <= 128
                    && T.all (\c -> isAlphaNum c || c `elem` ("-._" :: String)) trimmed
                    && not (T.isInfixOf ".." trimmed)
                    && not
                        ( any
                            (`T.isInfixOf` T.toLower trimmed)
                            ["password", "passwd", "secret", "token", "credential"]
                        )


-- | 識別マーカーの名前。原本の名前（UUID の組）と混ざらない。
markerName :: FilePath
markerName = ".owl-storage-id"


{- | マーカーを置く。フォルダがなければ到達不能として失敗し、作らない。
別の識別情報のマーカーがあれば上書きしない（別の共有を取り違えている）。
-}
writeMarker :: FilePath -> S.StorageIdentity -> IO (Either StorageError ())
writeMarker dir identity = do
    exists <- doesDirectoryExist dir
    if not exists
        then pure (Left ProviderUnreachable)
        else do
            current <- readMarker dir
            case current of
                Just found
                    | found == S.storageIdentityText identity -> pure (Right ())
                    | otherwise -> pure (Left ProviderUnreachable)
                Nothing -> storageIO do
                    (tmp, handle) <- openBinaryTempFile dir "owl-marker.tmp"
                    BS.hPut handle (TE.encodeUtf8 (S.storageIdentityText identity <> "\n"))
                    hClose handle
                    syncFile tmp
                    renameFile tmp (dir </> markerName)


-- | マウント先が登録済みの共有か（マーカーが一致するか）。
checkMarker :: FilePath -> S.StorageIdentity -> IO Bool
checkMarker dir identity =
    (== Just (S.storageIdentityText identity)) <$> readMarker dir


readMarker :: FilePath -> IO (Maybe Text)
readMarker dir = do
    let
        path = dir </> markerName
    exists <- doesFileExist path
    if not exists
        then pure Nothing
        else do
            outcome <- try @IOException (BS.readFile path)
            pure case outcome of
                Left _ -> Nothing
                Right bytes
                    | BS.length bytes > 256 -> Nothing
                    | otherwise -> Just (T.strip (TE.decodeUtf8Lenient bytes))
