-- | 鍵の更新・復旧・改ざん検出と、開発形式からの移行（設計書 9.8・9.16、Phase 6）。
module Infrastructure.Store.KeyRotationSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..))
import Data.Bits (xor)
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist)
import System.FilePath ((</>))
import Test.Hspec

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Domain.Book (TxHeader (..))
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (sha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (canonicalJson, encodeTxBody)
import Infrastructure.Crypto.Envelope (Header (..), inspectHeader)
import Infrastructure.Crypto.Recovery (RecoveryCode, newRecoveryCode)
import Infrastructure.OpenBook
import Infrastructure.Store.Initialize (initializeBook, recoverBookKeys, rotateBookKeys)
import Infrastructure.Store.Migration (migrateBook)
import Infrastructure.Store.Object (objectFiles)
import Infrastructure.Store.Tx (StoredBook (..), loadBook)
import Support.AppFixtures (createRequest, purchase)
import Support.History (History (..), closingHistory)
import Support.Store (memoryKeyStore, otherPeer, testPeer)
import Support.TempDir (withTempDir)


-- | 復旧コードを捕まえて帳簿を作り、作成と購入の 2 Tx を記録する。
setupBook :: KeyStore -> FilePath -> IO (RecoveryCode, OpenBook)
setupBook keys root = do
    captured <- newIORef Nothing
    initializeBook keys root testPeer (\code -> True <$ writeIORef captured (Just code))
        >>= either (fail . show) pure
    code <- readIORef captured >>= maybe (fail "復旧コードが捕まえられていない") pure
    opened <- openBook keys testPeer (User "owner") root >>= either (fail . show) pure
    created <- ran (runUseCase opened \env st -> createBook env st createRequest)
    recorded <- ran (runUseCase created \env st -> recordTransaction env st purchase)
    pure (code, recorded)
    where
        ran action = action >>= either (fail . show) (pure . fst)


objectVersions :: FilePath -> IO [Int]
objectVersions root = do
    files <- objectFiles root
    traverse
        ( \f -> do
            bytes <- BS.readFile f
            either fail (pure . fromIntegral . keyVersion . fst) (inspectHeader bytes)
        )
        [f | (Just _, f) <- files]


spec :: Spec
spec = describe "Phase 6 鍵と移行" do
    it "T6-02 rotates the data keys: old objects stay readable, new ones use the new version" $
        withTempDir \root -> do
            keys <- memoryKeyStore
            (code, recorded) <- setupBook keys root
            objectVersions root `shouldReturn` [1, 1]
            wrong <- newRecoveryCode
            rotateBookKeys keys root testPeer wrong >>= (`shouldSatisfy` isLeft')
            rotateBookKeys keys root testPeer code `shouldReturn` Right 2
            -- 更新直後も古い版のオブジェクトで帳簿が読める
            reopened <- openBook keys testPeer (User "owner") root >>= either (fail . show) pure
            openedState reopened `shouldBe` openedState recorded
            -- 以後の Tx は新しい版で暗号化される
            _ <- ran' (runUseCase reopened \env st -> recordTransaction env st purchase)
            versions <- objectVersions root
            versions `shouldContain` [2]
            versions `shouldContain` [1]
            checkBook keys testPeer root >>= (`shouldSatisfy` isRight')
    it "T6-02 recovers every key version on a new device from the recovery code alone" $
        withTempDir \root -> do
            keys <- memoryKeyStore
            (code, recorded) <- setupBook keys root
            rotateBookKeys keys root testPeer code `shouldReturn` Right 2
            reopened <- openBook keys testPeer (User "owner") root >>= either (fail . show) pure
            _ <- ran' (runUseCase reopened \env st -> recordTransaction env st purchase)
            -- 端末をすべて失った想定：新しい鍵の置き場と新しい端末 ID で復旧する
            fresh <- memoryKeyStore
            recoverBookKeys fresh root otherPeer code >>= (`shouldSatisfy` isRight')
            loaded <- loadBook fresh root otherPeer >>= either (fail . show) pure
            Map.size (storedTxs loaded) `shouldBe` 3
            storedState loaded `shouldNotBe` openedState recorded
    it "CR1 P-20 rejects a tampered or swapped stored object instead of reading it" $
        withTempDir \root -> do
            keys <- memoryKeyStore
            _ <- setupBook keys root
            files <- objectFiles root
            case [f | (Just _, f) <- files] of
                (first : second : _) -> do
                    original <- BS.readFile first
                    other <- BS.readFile second
                    -- 差替え：別のオブジェクトのバイト列を置く
                    BS.writeFile first other
                    loadBook keys root testPeer >>= (`shouldSatisfy` isLeft')
                    -- 改ざん：1 ビット変える
                    BS.writeFile first (flipLast original)
                    loadBook keys root testPeer >>= (`shouldSatisfy` isLeft')
                    BS.writeFile first original
                    loadBook keys root testPeer >>= (`shouldSatisfy` isRight')
                _ -> expectationFailure "オブジェクトが足りない"
    it "T6-03 migrates the development format and the replayed state matches" $
        withTempDir \root -> do
            history <- closingHistory
            let
                txs = [(h, toList events) | (h, events) <- historyTxs history]
            forM_ txs \(header, events) -> do
                -- 親のダイジェストは開発形式にはない。encodeTxBody が親参照を作るためだけに仮の値を渡す。
                body <- either (fail . show) pure (encodeTxBody (const (Just (sha256 "legacy"))) testPeer header events)
                let
                    Id tx = txId header
                    dir = root </> "tx" </> "2027" </> "03"
                createDirectoryIfMissing True dir
                LBS.writeFile (dir </> UUID.toString tx <> ".json") (canonicalJson (legacyBody body))
            BS.writeFile (root </> "owl.toml") "[book]\nformat = 1\n"
            keys <- memoryKeyStore
            captured <- newIORef Nothing
            migrateBook keys root testPeer True (\code -> True <$ writeIORef captured (Just code))
                `shouldReturn` Right (length txs)
            -- dry-run では移行元が変わらない
            doesDirectoryExist (root </> "store") `shouldReturn` False
            migrateBook keys root testPeer False (\code -> True <$ writeIORef captured (Just code))
                `shouldReturn` Right (length txs)
            doesDirectoryExist (root </> ".migrated-v1" </> "tx") `shouldReturn` True
            loaded <- loadBook keys root testPeer >>= either (fail . show) pure
            storedState loaded `shouldBe` historyState history
            Map.size (storedTxs loaded) `shouldBe` length txs
    where
        ran' action = action >>= either (fail . show) (pure . fst)
        isLeft' = either (const True) (const False)
        isRight' = either (const False) (const True)
        flipLast bytes = case BS.unsnoc bytes of
            Just (init', last') -> BS.snoc init' (last' `xor` 1)
            Nothing -> bytes


-- | 形式 2 の body を開発形式（形式 1）の形に落とす：親参照は Tx ID だけ、peer/epoch はない。
legacyBody :: Value -> Value
legacyBody (Object o) =
    Object $
        KeyMap.insert "format" (Number 1) $
            KeyMap.insert "book" (fromMaybe Null (KeyMap.lookup "repository" o)) $
                KeyMap.insert "link" link $
                    KeyMap.delete "repository" $
                        KeyMap.delete "peer" $
                            KeyMap.delete "epoch" o
    where
        link = case KeyMap.lookup "link" o of
            Just (Object l)
                | Just (Object ref) <- KeyMap.lookup "follows" l ->
                    Object (KeyMap.singleton "follows" (fromMaybe Null (KeyMap.lookup "tx" ref)))
                | Just (Array refs) <- KeyMap.lookup "merges" l ->
                    Object
                        ( KeyMap.insert "order" (fromMaybe Null (KeyMap.lookup "order" l)) $
                            KeyMap.singleton "merges" (Array (fmap txOf refs))
                        )
            Just other -> other
            Nothing -> Null
        txOf (Object ref) = fromMaybe Null (KeyMap.lookup "tx" ref)
        txOf other = other
legacyBody other = other
