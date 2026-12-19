{- | 状態キャッシュ（設計書 9.13.1）。

再生済みの 'BookState' を DEK で暗号化して @.owl\/cache\/state.bin@ に置く。
鍵は形式の版と末端の集合の TxDigest。キャッシュの Tx 集合が現在の
線形化の接頭辞と一致するときだけ、その続きから再生する。
派生データであり、正本の検証の根拠にしない。読めなければ黙って捨てる。
-}
module Infrastructure.Store.StateCache
    ( StateCache (..)
    , stateCachePath
    , readStateCache
    , writeStateCache
    )
where

import Control.Exception (IOException, try)
import Data.Aeson (object, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Set (Set)
import System.Directory (createDirectoryIfMissing, renameFile)
import System.FilePath ((</>))

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Domain.Book (BookState)
import Domain.Shared.Digest (TxDigest, digestHex, parseSha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (Stored (..), parseStored)

import Infrastructure.Crypto qualified as Crypto


data StateCache = StateCache {
    cacheTips :: Set TxDigest
    , cacheTxs :: Set (Id 'KTx)
    , cacheState :: BookState
    }
    deriving stock (Eq, Show)


stateCachePath :: FilePath -> FilePath
stateCachePath root = root </> ".owl" </> "cache" </> "state.bin"


aad :: ByteString
aad = "owl/state-cache/1"


readStateCache :: ScrubbedBytes -> FilePath -> IO (Maybe StateCache)
readStateCache key root = do
    file <- try (BS.readFile (stateCachePath root)) :: IO (Either IOException ByteString)
    pure do
        bytes <- either (const Nothing) Just file
        let
            (nonce, sealed) = BS.splitAt 24 bytes
        plain <- either (const Nothing) Just (Crypto.open key nonce aad sealed)
        value <- Aeson.decodeStrict plain
        parseMaybe parseCache value
    where
        parseCache = Aeson.withObject "state-cache" \o -> do
            format <- o .: "format"
            if format /= (1 :: Int)
                then fail "format"
                else do
                    tips <- o .: "tips"
                    txs <- o .: "txs"
                    stateValue <- o .: "state"
                    state <- either fail pure (parseStored stateValue)
                    pure
                        ( StateCache
                            (Set.fromList [d | Just d <- map parseSha256 tips])
                            (Set.fromList [Id uuid | Just uuid <- map UUID.fromText txs])
                            state
                        )


writeStateCache :: ScrubbedBytes -> FilePath -> StateCache -> IO ()
writeStateCache key root cache = do
    let
        plain =
            LBS.toStrict
                ( Aeson.encode
                    ( object
                        [ "format" .= (1 :: Int)
                        , "tips" .= map digestHex (Set.toList (cacheTips cache))
                        , "txs" .= [UUID.toText uuid | Id uuid <- Set.toList (cacheTxs cache)]
                        , "state" .= toStored (cacheState cache)
                        ]
                    )
                )
    sealed <- Crypto.seal key aad plain
    case sealed of
        Left _ -> pure ()
        Right (nonce, cipher) -> do
            let
                dir = root </> ".owl" </> "cache"
                path = stateCachePath root
                tmp = path <> ".tmp"
            _ <- try (createDirectoryIfMissing True dir >> BS.writeFile tmp (nonce <> cipher) >> renameFile tmp path) :: IO (Either IOException ())
            pure ()
