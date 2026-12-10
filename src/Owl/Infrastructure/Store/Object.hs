{- | 保存オブジェクトと Envelope（設計書 9.2）。

@
OWLOBJ\\n
{"aead":…,"format":1,"objectId":…,"repository":…}\\n      Envelope の見出し（正規化 JSON）
{"body":…,"kind":"Tx"}                                   中身（正規化 JSON）
@

* オブジェクトの ID は UUIDv7 で、内容から導かない（DR-053）。ファイル名は ID で、見出しの ID と一致しなければ拒否する。
* 見出しの帳簿 ID が @owl.toml@ と違うオブジェクト（他の帳簿からの差し替え）は拒否する。
* 中身は正規化した表現でなければ拒否する（9.2.3）。

ponytail: 暗号と署名は Phase 6（T6-01）。今は中身を暗号化せず、方式を @aead = "none/0"@ と明示する。
Phase 6 で XChaCha20-Poly1305（@xchacha20poly1305/1@）と Ed25519 の署名に置き換え、@none/0@ は読まない。
-}
module Owl.Infrastructure.Store.Object
    ( envelopeFormat
    , unencrypted
    , objectPath
    , objectFiles
    , encodeObject
    , decodeObject
    )
where

import Control.Monad (filterM, unless, when)
import Data.Aeson (Value (..), object, (.:), (.=))
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (dropExtension, takeExtension, takeFileName, (</>))

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Domain.Book (BookId)
import Owl.Domain.Shared.Id (Id (..))
import Owl.Infrastructure.Codec (canonicalJson, version)
import Owl.Infrastructure.Store.Layout (objectsDir)


envelopeFormat :: Int
envelopeFormat = 1


-- | 暗号化していないことを表す方式の ID（Phase 6 で廃止する）。
unencrypted :: Text
unencrypted = "none/0"


magic :: ByteString
magic = "OWLOBJ"


-- | @store/objects/<先頭2文字>/<object-id>.owl@
objectPath :: FilePath -> UUID -> FilePath
objectPath root objectId = objectsDir root </> take 2 name </> (name <> ".owl")
    where
        name = UUID.toString objectId


{- | 保存されているオブジェクトのファイル（ID の順。順序の根拠には使わない）。
名前が ID でない @.owl@ ファイルは 'Nothing' で返す（壊れたものとして報告する）。
-}
objectFiles :: FilePath -> IO [(Maybe UUID, FilePath)]
objectFiles root = do
    exists <- doesDirectoryExist (objectsDir root)
    if not exists
        then pure []
        else do
            shards <- map (objectsDir root </>) <$> listDirectory (objectsDir root)
            dirs <- filterM doesDirectoryExist shards
            files <- concat <$> traverse (\d -> map (d </>) <$> listDirectory d) dirs
            owl <- filterM doesFileExist [f | f <- files, takeExtension f == ".owl"]
            pure [(UUID.fromString (dropExtension (takeFileName f)), f) | f <- owl]


encodeObject :: UUID -> BookId -> Text -> Value -> LBS.ByteString
encodeObject objectId (Id repository) kind body =
    LBS.fromStrict magic
        <> "\n"
        <> canonicalJson
            ( object
                [ "format" .= envelopeFormat
                , "objectId" .= objectId
                , "repository" .= repository
                , "aead" .= unencrypted
                ]
            )
        <> "\n"
        <> canonicalJson (object ["kind" .= kind, "body" .= body])


{- | Envelope を開き、種類と body を返す。@expected@ はファイル名から分かるオブジェクトの ID（Manifest は 'Nothing'）。
帳簿・ID の違い、未知の方式・版、正規化されていない表現は拒否する。
-}
decodeObject :: BookId -> Maybe UUID -> ByteString -> Either String (Text, Value)
decodeObject (Id repository) expected bytes = case BC.split '\n' bytes of
    [m, header, payload] | m == magic -> do
        (objectId, owner) <- parse headerParser header
        when (any (/= objectId) expected) (Left "ファイル名とオブジェクトの ID が違う")
        unless (owner == repository) (Left "他の帳簿のオブジェクト")
        value <- Aeson.eitherDecodeStrict payload
        unless (LBS.toStrict (canonicalJson value) == payload) (Left "正規化されていない表現")
        Aeson.parseEither (Aeson.withObject "object" \o -> (,) <$> o .: "kind" <*> o .: "body") value
    _ -> Left "保存オブジェクトの形でない"
    where
        parse p raw = Aeson.eitherDecodeStrict raw >>= Aeson.parseEither p
        headerParser = Aeson.withObject "envelope" \o -> do
            version "Envelope の形式" envelopeFormat =<< o .: "format"
            aead <- o .: "aead"
            unless (aead == unencrypted) (fail ("読めない暗号の方式：" <> T.unpack aead))
            (,) <$> o .: "objectId" <*> o .: "repository"
