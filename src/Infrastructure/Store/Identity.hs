{- | 帳簿の識別 @owl.toml@（設計書 9.1.1・9.7）：帳簿の形式の版と Repository ID（= 'BookId'）。

会計上の意味を持つ情報は置かない（DEC-004）。帳簿の ID は 'BookCreated' の帳簿 ID と一致しなければならず（INV-016）、
読込で各 Tx の @repository@ と照らし合わせる。
ponytail: 組織 ID（@book.organization@）は Organization（Phase 6・8）を作るときに足す。
-}
module Infrastructure.Store.Identity
    ( bookFormat
    , identityFile
    , loadBookFormat
    , loadIdentity
    , saveIdentity
    )
where

import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Toml.Schema

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Data.UUID.Types qualified as UUID
import Toml qualified

import Domain.Book (BookId)
import Domain.Shared.Id (Id (..))
import Infrastructure.Store.Layout (StoreError (..), readStrict, writeDurably)


-- | 帳簿の形式：2 = Canonical Store（@store/@ の保存オブジェクトと Manifest）。
bookFormat :: Int
bookFormat = 2


identityFile :: FilePath -> FilePath
identityFile root = root </> "owl.toml"


loadBookFormat :: FilePath -> IO (Either StoreError (Maybe Int))
loadBookFormat root = do
    let
        file = identityFile root
    exists <- doesFileExist file
    if not exists
        then pure (Right Nothing)
        else do
            bytes <- readStrict file
            pure case TE.decodeUtf8' bytes of
                Left _ -> Left (Unreadable file "UTF-8 でない")
                Right t -> case Toml.decode t of
                    Toml.Success _ (FormatOnly format) -> Right (Just format)
                    Toml.Failure es -> Left (Unreadable file (unwords es))


-- | まだなければ 'Nothing'。新しすぎる形式は 'UnsupportedFormat'、読めなければ 'Unreadable'。
loadIdentity :: FilePath -> IO (Either StoreError (Maybe BookId))
loadIdentity root = do
    exists <- doesFileExist file
    if not exists
        then pure (Right Nothing)
        else do
            text <- TE.decodeUtf8' <$> readStrict file
            pure case text of
                Left _ -> Left (Unreadable file "UTF-8 でない")
                Right t -> Just <$> decodeIdentity t
    where
        file = identityFile root
        decodeIdentity t = do
            -- 形式を先に見る（新しい形式の知らない鍵を、壊れたファイルと取り違えない）
            format <- case Toml.decode t of
                Toml.Success _ (FormatOnly f) -> Right f
                Toml.Failure es -> Left (Unreadable file (unwords es))
            case compare format bookFormat of
                GT -> Left (UnsupportedFormat file format)
                LT -> Left (Unreadable file ("未知の帳簿の形式 " <> show format))
                EQ -> case Toml.decode t of
                    Toml.Success [] (IdentityFile book) -> Right book
                    Toml.Success ws _ -> Left (Unreadable file (unwords ws))
                    Toml.Failure es -> Left (Unreadable file (unwords es))


-- | 書く（同じ ID なら同じ内容になる）。帳簿の最初の Tx の前に書く。
saveIdentity :: FilePath -> BookId -> IO ()
saveIdentity root (Id book) =
    writeDurably root True (identityFile root) . TLE.encodeUtf8 . TL.fromStrict $
        T.unlines
            [ "# 帳簿の識別（設計書 9.1.1）。会計上の情報は置かない。"
            , "[book]"
            , "format = " <> T.show bookFormat
            , "id = \"" <> UUID.toText book <> "\""
            ]


newtype FormatOnly = FormatOnly Int


instance FromValue FormatOnly where
    fromValue = parseTableFromValue (FormatOnly <$> reqKeyOf "book" (parseTableFromValue formatKey))


newtype IdentityFile = IdentityFile BookId


instance FromValue IdentityFile where
    fromValue =
        parseTableFromValue
            (IdentityFile <$> reqKeyOf "book" (parseTableFromValue (formatKey *> reqKeyOf "id" bookIdOf)))


formatKey :: ParseTable l Int
formatKey = reqKey "format"


bookIdOf :: Value' l -> Matcher l BookId
bookIdOf v = do
    raw <- fromValue v
    maybe (failAt (Toml.valueAnn v) "not a book id") (pure . Id) (UUID.fromText raw)
