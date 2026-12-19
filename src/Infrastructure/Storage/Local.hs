{-# LANGUAGE CPP #-}

-- | ローカルと外付けディスク（9.12）。パスは端末側の引数に限定する。
module Infrastructure.Storage.Local
    ( StorageError (..)
    , localInput
    , requireOperation
    , objectName
    , readOriginal
    , writeOriginal
    , orphans
    , asResult
    , storageIO
    , mountedCapabilities
    )
where

import Control.Exception (bracketOnError)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.Text (Text)
import System.Directory
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error

import Data.ByteString qualified as BS
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID


#if defined(mingw32_HOST_OS)
import Foreign.C.String (CWString, peekCWString, withCWString)
import Foreign.C.Types (CInt (..))
import Foreign (Word32, allocaArray)
import System.FilePath (makeRelative)
#else
import System.Posix.Files (deviceID, fileID, getFileStatus)
#endif

import Domain.Shared.Digest (ObjectHash, digestHex, sha256Text)
import Domain.Shared.Id (Id (..), parseId)
import Infrastructure.Store.Layout (renameDurably, syncFile)

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


data StorageError
    = ProviderUnreachable
    | PermissionDenied
    | ObjectMissing
    | StorageFull
    | UnsupportedOperation S.StorageOperation
    | ProviderFailure
    | BadHash
    | -- | エンドポイントの方式に対応していない（https 等。黙って平文に落とさない）
      EndpointUnsupported
    deriving stock (Eq, Show)


storageIO :: IO a -> IO (Either StorageError a)
storageIO action = catchIOError (Right <$> action) \e -> pure (Left (reason e))
    where
        reason e
            | isPermissionError e = PermissionDenied
            | isFullError e = StorageFull
            | isDoesNotExistError e = ObjectMissing
            | otherwise = ProviderFailure


asResult :: StorageError -> S.VerificationResult
asResult = \case
    UnsupportedOperation op -> S.NotPerformed (T.show op)
    ObjectMissing -> S.Failed S.ObjectNotFound
    PermissionDenied -> S.Failed S.AccessDenied
    ProviderUnreachable -> S.Failed S.StorageUnreachable
    BadHash -> S.Failed S.HashMismatch
    StorageFull -> S.Failed (S.OtherFailure "StorageFull")
    ProviderFailure -> S.Failed S.ReadError
    EndpointUnsupported -> S.NotPerformed "EndpointUnsupported"


-- | マウントされた保存先（ローカル・外付け・NAS）で使える操作。
mountedCapabilities :: Set.Set S.StorageOperation
mountedCapabilities = operations


operations :: Set.Set S.StorageOperation
operations =
    Set.fromList
        [ S.ReadObject
        , S.WriteObject
        , S.VerifyObject
        , S.ListObjects
        , S.GetMetadata
        , S.CheckAvailability
        , S.EnumerateCandidates
        ]


requireOperation :: S.StorageOperation -> Either StorageError ()
requireOperation op
    | Set.member op operations = Right ()
    | otherwise = Left (UnsupportedOperation op)


localInput :: FilePath -> IO (Either StorageError S.StorageInput)
localInput dir = do
    result <- storageIO (canonicalizePath dir >>= volumeIdentity)
    pure do
        value <- either (const (Left ProviderUnreachable)) Right result
        let
            token = digestHex (sha256Text value :: ObjectHash)
        identity <- maybe (Left ProviderFailure) Right (S.mkStorageIdentity token)
        pure (S.StorageInput S.LocalFilesystem identity operations [])

#if defined(mingw32_HOST_OS)
foreign import ccall safe "GetVolumePathNameW" volumePath :: CWString -> CWString -> Word32 -> IO CInt
foreign import ccall safe "GetVolumeNameForVolumeMountPointW" volumeName :: CWString -> CWString -> Word32 -> IO CInt

volumeIdentity :: FilePath -> IO Text
volumeIdentity dir = do
    root <- query volumePath dir
    volume <- query volumeName root
    pure (T.toCaseFold (T.pack (volume <> makeRelative root dir)))
    where
        query f path = withCWString path \source -> allocaArray 32768 \buffer -> do
            ok <- f source buffer 32768
            when (ok == 0) (fail "volume")
            peekCWString buffer
#else
volumeIdentity :: FilePath -> IO Text
volumeIdentity dir = do
    info <- getFileStatus dir
    pure (T.show (deviceID info) <> ":" <> T.show (fileID info))
#endif


objectName :: E.EvidenceId -> E.ArtifactId -> FilePath
objectName (Id e) (Id a) = UUID.toString e <> "_" <> UUID.toString a


-- | 正式な ID の組だけを扱い、保存先にある無関係なファイルは読まない。
orphans :: FilePath -> E.EvidenceState -> IO [(E.EvidenceId, E.ArtifactId)]
orphans dir state = do
    files <- listDirectory dir
    pure
        [ (e, a)
        | name <- files
        , [left, right] <- [T.splitOn "_" (T.pack name)]
        , Just e <- [parseId left]
        , Just a <- [parseId right]
        , Nothing <- [E.findEvidence e state]
        , objectName e a == name
        ]


readOriginal :: FilePath -> E.EvidenceId -> E.ArtifactId -> IO (Either StorageError ByteString)
readOriginal dir e a = do
    online <- doesDirectoryExist dir
    if not online
        then pure (Left ProviderUnreachable)
        else storageIO do
            let
                path = dir </> objectName e a
            link <- pathIsSymbolicLink path
            when link (fail "symbolic link")
            BS.readFile path


writeOriginal
    :: FilePath -> E.EvidenceId -> E.ArtifactId -> ByteString -> IO (Either StorageError ())
writeOriginal dir e a bytes = storageIO do
    let
        final = dir </> objectName e a
        cleanup (tmp, h) = do
            hClose h
            removeFile tmp
    bracketOnError (openBinaryTempFile dir "owl.tmp") cleanup \(tmp, h) -> do
        BS.hPut h bytes
        hClose h
        syncFile tmp
        checked <- BS.readFile tmp
        unless (E.hashContent checked == E.hashContent bytes) (fail "read back")
        renameDurably False tmp final
