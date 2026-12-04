{- | 利用者設定（設計書 11.7.2）：画面の言語・カラーテーマ・通信の表示の行が消えるまでの秒数。

端末ごと・利用者ごとの設定で、帳簿（Canonical Store）には入れない。秘密を含まない。
読めない設定ファイルを黙って既定値に置き換えない（NFR-REL-005）。呼び出し側が知らせてから既定値を使う。
-}
module Owl.Interface.Preferences
    ( Preferences (..)
    , Theme (..)
    , PreferencesError (..)
    , defaultPreferences
    , pulseChoices
    , loadPreferences
    , savePreferences
    , preferencesFile
    )
where

import Control.Exception (IOException, try)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser)
import Data.Text (Text)
import System.Directory
    ( XdgDirectory (..)
    , createDirectoryIfMissing
    , doesFileExist
    , getXdgDirectory
    , renameFile
    )
import System.FilePath (takeDirectory, (</>))

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS

import Owl.Interface.Catalog.Language (Language (..))


-- | 画面の色の組。
data Theme
    = -- | 緑の燐光（既定）
      Phosphor
    | -- | 琥珀色の端末
      Amber
    | -- | 色を使わない（明るさと太さだけ）
      Monochrome
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data Preferences = Preferences
    { prefLanguage :: Language
    , prefTheme :: Theme
    , prefPulseSeconds :: Int
    -- ^ 通信の表示の行が消えるまでの秒数（'pulseChoices' のどれか）
    }
    deriving stock (Eq, Show)


data PreferencesError
    = PreferencesUnreadable FilePath
    | PreferencesNotSaved FilePath
    deriving stock (Eq, Show)


defaultPreferences :: Preferences
defaultPreferences = Preferences English Phosphor 6


-- | 選べる秒数（昇順）。
pulseChoices :: [Int]
pulseChoices = [2, 4, 6, 8, 10, 15, 20, 30]


-- | 保存先：利用者の設定のフォルダ（Windows では @%APPDATA%\\owl@）。
preferencesFile :: IO FilePath
preferencesFile = (</> "settings.json") <$> getXdgDirectory XdgConfig "owl"


-- | まだ保存していなければ既定値。読めなければ 'PreferencesUnreadable'。
loadPreferences :: FilePath -> IO (Either PreferencesError Preferences)
loadPreferences file = do
    exists <- doesFileExist file
    if not exists
        then pure (Right defaultPreferences)
        else do
            bytes <- try (BS.readFile file) :: IO (Either IOException BS.ByteString)
            pure case Aeson.decodeStrict =<< either (const Nothing) Just bytes of
                Just (Stored p) -> Right p
                Nothing -> Left (PreferencesUnreadable file)


-- | 一時ファイルに書いてから置き換える（書きかけの設定を残さない）。
savePreferences :: FilePath -> Preferences -> IO (Either PreferencesError ())
savePreferences file p = do
    written <- try do
        createDirectoryIfMissing True (takeDirectory file)
        LBS.writeFile temporary (Aeson.encode (Stored p))
        renameFile temporary file
    pure (either (\(_ :: IOException) -> Left (PreferencesNotSaved file)) Right written)
    where
        temporary = file <> ".tmp"


-- | 保存の形式（版 1）。
newtype Stored = Stored Preferences


formatVersion :: Int
formatVersion = 1


instance ToJSON Stored where
    toJSON (Stored p) =
        object
            [ "version" .= formatVersion
            , "language" .= languageCode (prefLanguage p)
            , "theme" .= themeCode (prefTheme p)
            , "pulseSeconds" .= prefPulseSeconds p
            ]


instance FromJSON Stored where
    parseJSON = withObject "preferences" \o -> do
        version <- o .: "version"
        if version /= formatVersion
            then fail "unsupported preferences version"
            else
                fmap Stored $
                    Preferences
                        <$> (o .: "language" >>= fromCode languageCode)
                        <*> (o .: "theme" >>= fromCode themeCode)
                        <*> (o .: "pulseSeconds" >>= \s -> if s `elem` pulseChoices then pure s else fail "duration")


fromCode :: (Bounded a, Enum a) => (a -> Text) -> Text -> Parser a
fromCode code t = maybe (fail "unknown code") pure (lookup t [(code v, v) | v <- [minBound .. maxBound]])


languageCode :: Language -> Text
languageCode = \case
    English -> "en"
    Japanese -> "ja"


themeCode :: Theme -> Text
themeCode = \case
    Phosphor -> "phosphor"
    Amber -> "amber"
    Monochrome -> "monochrome"
