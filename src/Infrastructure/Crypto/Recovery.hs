-- | 24 語の復旧コードと、組織ルート・版付きの DEK/EEK の復旧パッケージ。
module Infrastructure.Crypto.Recovery
    ( RecoveryCode
    , newRecoveryCode
    , readRecoveryCode
    , displayRecoveryCode
    , recoveryWords
    , confirmWord
    , dictionaryCandidates
    , initializeKeys
    , recoverKeys
    )
where

import Control.Monad (filterM, unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Crypto.Error (CryptoFailable (..))
import Crypto.Random (getRandomBytes)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import System.Directory (doesFileExist, getCurrentDirectory)
import System.Environment (getExecutablePath)
import System.FilePath (takeDirectory, (</>))
import System.IO (Handle, hPutBuf)

import Crypto.Hash qualified as Hash
import Crypto.PubKey.Curve25519 qualified as X
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Infrastructure.Crypto
import Infrastructure.Crypto.KeyStore
import Paths_owl (getDataFileName)


newtype RecoveryCode = RecoveryCode ScrubbedBytes


instance Show RecoveryCode where show _ = "<復旧コード>"


instance Eq RecoveryCode where
    RecoveryCode a == RecoveryCode b = BA.constEq a b


uuid :: UUID -> ByteString
uuid = LBS.toStrict . UUID.toByteString


{- | 語彙ファイルの場所：通常はデータディレクトリ（@owl_datadir@）。
dist-newstyle の実行ファイルを直接叩く開発時など、そこに無い場合は実行ファイルと
作業フォルダの祖先から @data/bip39-english.txt@ を探す。見つからなければ、
探した場所と対処を示して失敗する。
-}
dictionaryPath :: IO FilePath
dictionaryPath = do
    installed <- getDataFileName "data/bip39-english.txt"
    exe <- getExecutablePath
    cwd <- getCurrentDirectory
    let candidates = dictionaryCandidates installed exe cwd
    existing <- filterM doesFileExist candidates
    case existing of
        path : _ -> pure path
        [] ->
            fail
                ( "復旧コードの語彙ファイル（data/bip39-english.txt）が見つかりません。探した場所: "
                    <> unwords candidates
                    <> "。OWLをインストールするか、cabal run で実行するか、owl_datadir を設定してください。"
                )


-- | 語彙ファイルの候補：データディレクトリ、実行ファイルの祖先、作業フォルダの祖先（近い順）。
dictionaryCandidates :: FilePath -> FilePath -> FilePath -> [FilePath]
dictionaryCandidates installed exe cwd =
    installed : concatMap ancestors [takeDirectory exe, cwd]
    where
        ancestors dir =
            [ ancestor </> "data" </> "bip39-english.txt"
            | ancestor <- take 12 (iterate takeDirectory dir)
            ]


-- BIP-39 English の 256 bit の乱数と 8 bit のチェックサム。
newRecoveryCode :: IO RecoveryCode
newRecoveryCode = do
    path <- dictionaryPath
    dictionary <- BC.lines <$> BS.readFile path
    unless
        ( length dictionary == 2048
            && show (Hash.hashWith Hash.SHA256 (BC.unlines dictionary))
                == "2f5eed53a4727b4bf8880d8f3f199efc90e58503646d9ff8eff3a2ed3b24dbda"
        )
        (fail "復旧コードの語彙ファイルが不正")
    entropy <- getRandomBytes 32 :: IO ScrubbedBytes
    let
        checksum = BS.head (BA.convert (Hash.hashWith Hash.SHA256 entropy))
        byte i =
            if i == 32
                then fromIntegral checksum
                else if i < 32 then fromIntegral (BA.index entropy i) else 0 :: Int
        index n =
            let
                (i, bit) = (11 * n) `divMod` 8
                window = shiftL (byte i) 16 .|. shiftL (byte (i + 1)) 8 .|. byte (i + 2)
            in
                shiftR window (13 - bit) .&. 2047
        words' = [BA.convert (dictionary !! index n) :: ScrubbedBytes | n <- [0 .. 23]]
    pure (RecoveryCode (mconcat (separate words')))
    where
        separate [] = []
        separate (w : ws) = w : concatMap (\word -> [BA.convert (" " :: ByteString), word]) ws


readRecoveryCode :: ByteString -> Either String RecoveryCode
readRecoveryCode input = case BC.words input of
    ws
        | length ws == 24 && all (BS.all (\c -> c >= 97 && c <= 122)) ws ->
            Right (RecoveryCode (BA.convert (BC.unwords ws)))
    _ -> Left "復旧コードは英小文字の 24 語"


displayRecoveryCode :: Handle -> RecoveryCode -> IO ()
displayRecoveryCode h (RecoveryCode raw) = BA.withByteArray raw (\p -> hPutBuf h p (BA.length raw))


{- | 画面に一度だけ示す 24 語（9.8.5）。
ponytail: 表示のために消去されない 'Text' へ写す。画面のメモリに残るのを避けるなら、描画を ScrubbedBytes から直接行う。
-}
recoveryWords :: RecoveryCode -> [Text]
recoveryWords (RecoveryCode raw) = T.words (TE.decodeLatin1 (BA.convert raw))


confirmWord :: Int -> ByteString -> RecoveryCode -> Bool
confirmWord index word (RecoveryCode raw) =
    case drop index (zip starts (spaces <> [BA.length raw])) of
        (start, end) : _ | index >= 0 -> BA.constEq (BA.take (end - start) (BA.drop start raw)) word
        _ -> False
    where
        spaces = [i | i <- [0 .. BA.length raw - 1], BA.index raw i == 32]
        starts = 0 : map (+ 1) spaces


checked :: CryptoFailable a -> Either String a
checked (CryptoPassed a) = Right a
checked (CryptoFailed _) = Left "鍵の形式が不正"


saveSlot :: KeyStore -> UUID -> UUID -> KeySlot -> ScrubbedBytes -> ExceptT String IO ()
saveSlot keys repo peer slot value = do
    before <-
        ExceptT
            (fmap (either (const (Left "E-CRY-001 KeyStoreUnavailable")) Right) (readKey keys repo peer slot))
    case before of
        Just old -> unless (BA.constEq old value) (throwError "既に異なる鍵が登録されている")
        Nothing ->
            ExceptT
                ( fmap
                    (either (const (Left "E-CRY-001 KeyStoreUnavailable")) Right)
                    (writeKey keys repo peer slot value)
                )


initializeKeys :: KeyStore -> UUID -> UUID -> RecoveryCode -> IO (Either String ByteString)
initializeKeys keys repo peer (RecoveryCode code) = runExceptT do
    root <- liftIO Ed.generateSecretKey
    signer <- liftIO Ed.generateSecretKey
    exchange <- liftIO X.generateSecretKey
    dek <- liftIO (getRandomBytes 32)
    eek <- liftIO (getRandomBytes 32)
    salt <- liftIO (getRandomBytes 16)
    recovery <- ExceptT (pure (deriveRecoveryKey code salt))
    let
        header = "OWLRPK1" <> uuid repo <> uuid peer <> salt
        public = Ed.toPublic signer
        bundle = mconcat [BA.convert root, dek, eek, BA.convert public] :: ScrubbedBytes
        signed = bundle <> BA.convert (Ed.sign signer public bundle)
    (nonce, ciphertext) <- ExceptT (sealBytes recovery header signed)
    mapM_
        (uncurry (saveSlot keys repo peer))
        [ (RootKey, BA.convert root)
        , (SigningKey, BA.convert signer)
        , (ExchangeKey, BA.convert exchange)
        , (DataKey 1, dek)
        , (EvidenceKey 1, eek)
        , (TrustedSigner peer 1, BA.convert public)
        ]
    pure (header <> nonce <> ciphertext)


recoverKeys :: KeyStore -> UUID -> UUID -> RecoveryCode -> ByteString -> IO (Either String ())
recoverKeys keys repo newPeer (RecoveryCode code) package = runExceptT do
    let
        (header, payload) = BS.splitAt 55 package
        (nonce, ciphertext) = BS.splitAt 24 payload
    unless
        (BS.length package == 287 && BS.take 23 header == "OWLRPK1" <> uuid repo)
        (throwError "復旧パッケージの形式または帳簿が違う")
    oldPeer <-
        maybe
            (throwError "復旧元の端末 ID が不正")
            pure
            (UUID.fromByteString (LBS.fromStrict (BS.take 16 (BS.drop 23 header))))
    when (oldPeer == newPeer) (throwError "復旧には新しい端末 ID が必要")
    recovery <- ExceptT (pure (deriveRecoveryKey code (BS.drop 39 header)))
    plain <- ExceptT (pure (openBytes recovery nonce header ciphertext :: Either String ScrubbedBytes))
    let
        (bundle, signature) = BA.splitAt 128 plain
        at n = BA.take 32 (BA.drop n bundle)
    trusted <- ExceptT (pure (checked (Ed.publicKey (at 96))))
    proof <- ExceptT (pure (checked (Ed.signature signature)))
    unless (Ed.verify trusted bundle proof) (throwError "復旧パッケージの署名が不正")
    signer <- liftIO Ed.generateSecretKey
    exchange <- liftIO X.generateSecretKey
    mapM_
        (uncurry (saveSlot keys repo newPeer))
        [ (RootKey, at 0)
        , (DataKey 1, at 32)
        , (EvidenceKey 1, at 64)
        , (TrustedSigner oldPeer 1, at 96)
        , (SigningKey, BA.convert signer)
        , (ExchangeKey, BA.convert exchange)
        , (TrustedSigner newPeer 1, BA.convert (Ed.toPublic signer))
        ]
