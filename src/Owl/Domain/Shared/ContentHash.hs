-- | 内容の SHA-256 と、構造化した内容を連結する際の境界の符号化。
module Owl.Domain.Shared.ContentHash
    ( ContentHash
    , parseContentHash
    , hashContent
    , hashText
    , frameFields
    )
where

import Data.ByteString (ByteString)
import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)
import Numeric (showHex)

import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as Text


newtype ContentHash = ContentHash Text
    deriving stock (Data, Eq, Generic, Ord, Show)


parseContentHash :: Text -> Maybe ContentHash
parseContentHash raw
    | T.length raw == 64 && T.all isHex raw = Just (ContentHash (T.toLower raw))
    | otherwise = Nothing
    where
        isHex c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f') || ('A' <= c && c <= 'F')


hashContent :: ByteString -> ContentHash
hashContent = ContentHash . T.concat . map toHex . BS.unpack . SHA256.hash
    where
        toHex byte = T.justifyRight 2 '0' (T.pack (showHex byte ""))


hashText :: Text -> ContentHash
hashText = hashContent . Text.encodeUtf8


frameFields :: [Text] -> Text
frameFields = T.concat . map (\value -> T.pack (show (T.length value)) <> ":" <> value)
