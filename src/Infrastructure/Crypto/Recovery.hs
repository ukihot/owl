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
    , rotateKeys
    , verifyRecoveryPackage
    )
where

import Control.Monad (filterM, forM_, unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Crypto.Error (CryptoFailable (..))
import Crypto.Random (getRandomBytes)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word32)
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
    let
        candidates = dictionaryCandidates installed exe cwd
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


-- | 復旧パッケージの中身：作成した端末、Organization Root 鍵、その端末の署名公開鍵、版ごとの DEK/EEK。
data Package = Package UUID ScrubbedBytes ScrubbedBytes [(ScrubbedBytes, ScrubbedBytes)]


-- | 復旧パッケージの形式。
sealPackage
    :: UUID
    -> UUID
    -> Ed.SecretKey
    -> ScrubbedBytes
    -> ScrubbedBytes
    -> [(ScrubbedBytes, ScrubbedBytes)]
    -> IO (Either String ByteString)
sealPackage repo peer signer code root versions = do
    salt <- getRandomBytes 16
    let
        header = "OWLRPK2" <> uuid repo <> uuid peer <> salt
        public = Ed.toPublic signer
        count = fromIntegral (length versions) :: Word32
        bundle =
            mconcat
                ( [ BA.convert
                        ( BS.pack
                            [ fromIntegral (count `div` 16777216)
                            , fromIntegral (count `div` 65536)
                            , fromIntegral (count `div` 256)
                            , fromIntegral count
                            ]
                        )
                  , root
                  , BA.convert public
                  ]
                    <> concatMap (\(dek, eek) -> [dek, eek]) versions
                )
                :: ScrubbedBytes
        signed = bundle <> BA.convert (Ed.sign signer public bundle)
    case deriveRecoveryKey code salt of
        Left e -> pure (Left e)
        Right recovery ->
            fmap (\(nonce, ciphertext) -> header <> nonce <> ciphertext) <$> sealBytes recovery header signed


openPackage :: UUID -> ScrubbedBytes -> ByteString -> Either String Package
openPackage repo code package = do
    let
        (header, payload) = BS.splitAt 55 package
        (nonce, ciphertext) = BS.splitAt 24 payload
        magic = BS.take 7 header
    unless'
        ( BS.length header == 55
            && BS.take 16 (BS.drop 7 header) == uuid repo
            && magic == "OWLRPK2"
        )
        "復旧パッケージの形式または帳簿が違う"
    oldPeer <-
        maybe
            (Left "復旧元の端末 ID が不正")
            Right
            (UUID.fromByteString (LBS.fromStrict (BS.take 16 (BS.drop 23 header))))
    recovery <- deriveRecoveryKey code (BS.drop 39 header)
    plain <- openBytes recovery nonce header ciphertext :: Either String ScrubbedBytes
    let
        (bundle, signature) = BA.splitAt (BA.length plain - 64) plain
        at n = BA.take 32 (BA.drop n bundle)
    (root, publicBytes, versions) <- do
        let
            countBytes = BA.convert (BA.take 4 bundle) :: ByteString
            count =
                foldl' (\n b -> n * 256 + fromIntegral b) 0 (BS.unpack countBytes) :: Int
        unless' (count >= 1 && count <= 10000 && BA.length bundle == 68 + 64 * count) "復旧パッケージの形式が違う"
        pure
            ( at 4
            , at 36
            , [(at (68 + 64 * i), at (100 + 64 * i)) | i <- [0 .. count - 1]]
            )
    trusted <- checked (Ed.publicKey publicBytes)
    proof <- checked (Ed.signature signature)
    unless' (Ed.verify trusted bundle proof) "復旧パッケージの署名が不正"
    pure (Package oldPeer root publicBytes versions)
    where
        unless' True _ = Right ()
        unless' False e = Left e


initializeKeys :: KeyStore -> UUID -> UUID -> RecoveryCode -> IO (Either String ByteString)
initializeKeys keys repo peer (RecoveryCode code) = runExceptT do
    root <- liftIO Ed.generateSecretKey
    signer <- liftIO Ed.generateSecretKey
    exchange <- liftIO X.generateSecretKey
    dek <- liftIO (getRandomBytes 32)
    eek <- liftIO (getRandomBytes 32)
    package <- ExceptT (sealPackage repo peer signer code (BA.convert root) [(dek, eek)])
    mapM_
        (uncurry (saveSlot keys repo peer))
        [ (RootKey, BA.convert root)
        , (SigningKey, BA.convert signer)
        , (ExchangeKey, BA.convert exchange)
        , (DataKey 1, dek)
        , (EvidenceKey 1, eek)
        , (TrustedSigner peer 1, BA.convert (Ed.toPublic signer))
        ]
    pure package


recoverKeys :: KeyStore -> UUID -> UUID -> RecoveryCode -> ByteString -> IO (Either String ())
recoverKeys keys repo newPeer (RecoveryCode code) package = runExceptT do
    Package oldPeer root publicBytes versions <- ExceptT (pure (openPackage repo code package))
    when (oldPeer == newPeer) (throwError "復旧には新しい端末 ID が必要")
    signer <- liftIO Ed.generateSecretKey
    exchange <- liftIO X.generateSecretKey
    mapM_
        (uncurry (saveSlot keys repo newPeer))
        ( [ (RootKey, root)
          , (TrustedSigner oldPeer 1, publicBytes)
          , (SigningKey, BA.convert signer)
          , (ExchangeKey, BA.convert exchange)
          , (TrustedSigner newPeer 1, BA.convert (Ed.toPublic signer))
          ]
            <> concat
                [ [(DataKey v, dek), (EvidenceKey v, eek)]
                | (v, (dek, eek)) <- zip [1 ..] versions
                ]
        )


{- | DEK/EEK の新しい版を作り、復旧パッケージを作り直す（9.8.4・9.8.5）。
復旧コードで既存のパッケージを開けることと、この端末の鍵がパッケージと一致することを確かめてから進める。
途中で中断して新しい版の鍵だけが登録されていた場合は、それを再利用して同じ更新をやり直せる。
古い版の鍵は消さない（古いオブジェクトを読むため）。
-}
rotateKeys
    :: KeyStore -> UUID -> UUID -> RecoveryCode -> ByteString -> IO (Either String (Word32, ByteString))
rotateKeys keys repo peer (RecoveryCode code) package = runExceptT do
    Package _ root _ versions <- ExceptT (pure (openPackage repo code package))
    signerSeed <- requiredSlot keys repo peer SigningKey
    signer <- ExceptT (pure (checked (Ed.secretKey signerSeed)))
    heldRoot <- requiredSlot keys repo peer RootKey
    unless (BA.constEq heldRoot root) (throwError "この端末の Organization Root 鍵が復旧パッケージと違う")
    forM_ (zip [1 ..] versions) \(v, (dek, eek)) -> do
        heldDek <- requiredSlot keys repo peer (DataKey v)
        heldEek <- requiredSlot keys repo peer (EvidenceKey v)
        unless
            (BA.constEq heldDek dek && BA.constEq heldEek eek)
            (throwError "この端末のデータ鍵が復旧パッケージと違う")
    let
        next = fromIntegral (length versions) + 1
    dek <- freshSlot keys repo peer (DataKey next)
    eek <- freshSlot keys repo peer (EvidenceKey next)
    renewed <- ExceptT (sealPackage repo peer signer code root (versions <> [(dek, eek)]))
    pure (next, renewed)


requiredSlot :: KeyStore -> UUID -> UUID -> KeySlot -> ExceptT String IO ScrubbedBytes
requiredSlot keys repo peer slot =
    liftIO (readKey keys repo peer slot) >>= \case
        Left _ -> throwError "E-CRY-001 KeyStoreUnavailable"
        Right Nothing -> throwError "帳簿の鍵がこの端末に登録されていない"
        Right (Just key) -> pure key


-- | 既に登録されていればそれを、なければ新しく作って登録する（中断した更新の再実行）。
freshSlot :: KeyStore -> UUID -> UUID -> KeySlot -> ExceptT String IO ScrubbedBytes
freshSlot keys repo peer slot =
    liftIO (readKey keys repo peer slot) >>= \case
        Left _ -> throwError "E-CRY-001 KeyStoreUnavailable"
        Right (Just key) -> pure key
        Right Nothing -> do
            key <- liftIO (getRandomBytes 32)
            saveSlot keys repo peer slot key
            pure key


-- | 復旧コードがパッケージを開け、この端末の鍵と一致するか（鍵は変えない）。
verifyRecoveryPackage
    :: KeyStore -> UUID -> UUID -> RecoveryCode -> ByteString -> IO Bool
verifyRecoveryPackage keys repo peer (RecoveryCode code) package =
    case openPackage repo code package of
        Left _ -> pure False
        Right (Package _ root _ versions) -> do
            heldRoot <- readKey keys repo peer RootKey
            held <- traverse heldVersion (zip [1 ..] versions)
            pure (same heldRoot root && and held)
    where
        same held expected = case held of
            Right (Just bytes) -> BA.constEq bytes expected
            _ -> False
        heldVersion (v, (dek, eek)) = do
            heldDek <- readKey keys repo peer (DataKey v)
            heldEek <- readKey keys repo peer (EvidenceKey v)
            pure (same heldDek dek && same heldEek eek)
