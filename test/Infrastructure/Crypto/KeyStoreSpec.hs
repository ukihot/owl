-- | 鍵の置き場（9.8.2）：大きさの検査・未登録の区別と、テストが OS の資格情報ストアに触れないこと。
module Infrastructure.Crypto.KeyStoreSpec (spec) where

import Control.Monad (forM)
import Data.ByteArray (ScrubbedBytes)
import Data.UUID.Types (UUID)
import System.FilePath (takeFileName)
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Infrastructure.Crypto.KeyStore
import Support.SourceFiles (haskellFiles)
import Support.Store (memoryKeyStore, testPeer)


repository :: UUID
repository = UUID.fromWords64 0x0194d0aa5b1e7c3d 0x0000000000000001


bytes :: Int -> ScrubbedBytes
bytes n = BA.pack (replicate n 7)


-- | 置き場の値をそのまま返す（大きさの検査を通らない値を作るため）。
storing :: ScrubbedBytes -> KeyStore
storing value = KeyStore (\_ -> pure (Right (Just value))) (\_ _ -> pure (Right ()))


spec :: Spec
spec = describe "KeyStore 9.8.2" $ do
    it "reads back what it wrote, by book, device and slot" $ do
        keys <- memoryKeyStore
        writeKey keys repository testPeer SigningKey (bytes 32) `shouldReturn` Right ()
        fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey
            `shouldReturn` Right (Just (replicate 32 7))
    it "tells an unregistered key from a failure of the store" $ do
        keys <- memoryKeyStore
        fmap (fmap BA.unpack) <$> readKey keys repository testPeer RootKey `shouldReturn` Right Nothing
        fmap (fmap BA.unpack) <$> readKey keys repository testPeer (DataKey 2) `shouldReturn` Right Nothing
    it "refuses to write a key that is not 256 bits, leaving nothing behind" $ do
        keys <- memoryKeyStore
        writeKey keys repository testPeer SigningKey (bytes 31) `shouldReturn` Left InvalidKeySize
        writeKey keys repository testPeer SigningKey (bytes 33) `shouldReturn` Left InvalidKeySize
        fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey `shouldReturn` Right Nothing
    it "refuses a stored value that is not 256 bits" $ do
        fmap (fmap BA.unpack) <$> readKey (storing (bytes 31)) repository testPeer SigningKey
            `shouldReturn` Left InvalidKeySize
        fmap (fmap BA.unpack) <$> readKey (storing (bytes 32)) repository testPeer SigningKey
            `shouldReturn` Right (Just (replicate 32 7))
    it "FR-STG-007 stores a variable-length storage credential apart from keys" $ do
        keys <- memoryKeyStore
        writeCredential keys repository testPeer "storage/abc123" (bytes 40) `shouldReturn` Right ()
        fmap (fmap BA.unpack) <$> readCredential keys repository testPeer "storage/abc123"
            `shouldReturn` Right (Just (replicate 40 7))
        -- 鍵のスロットとは混ざらない
        fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey `shouldReturn` Right Nothing
        fmap (fmap BA.unpack) <$> readCredential keys repository testPeer "storage/other"
            `shouldReturn` Right Nothing
    it "FR-STG-007 refuses empty, oversized or badly named credentials" $ do
        keys <- memoryKeyStore
        writeCredential keys repository testPeer "storage/abc" (bytes 0) `shouldReturn` Left InvalidKeySize
        writeCredential keys repository testPeer "storage/abc" (bytes 4097)
            `shouldReturn` Left InvalidKeySize
        writeCredential keys repository testPeer "../escape" (bytes 40) `shouldReturn` Left InvalidKeySize
        writeCredential keys repository testPeer "Storage/ABC" (bytes 40) `shouldReturn` Left InvalidKeySize
        readCredential keys repository testPeer "../escape" `shouldReturn` Left InvalidKeySize
    it "is never the OS credential store in tests and benchmarks (they must not touch the host)" $ do
        files <- concat <$> mapM haskellFiles ["test", "bench"]
        length files `shouldSatisfy` (> 10)
        found <- forM [f | f <- files, takeFileName f /= "KeyStoreSpec.hs"] \file -> do
            source <- TE.decodeUtf8Lenient <$> BS.readFile file
            pure [file | T.pack "osKeyStore" `T.isInfixOf` source]
        concat found `shouldBe` []
