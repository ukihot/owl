-- | 端末ごとの保存先設定と、暗号化した原本（9.12.1・9.12.2、Phase 13）。
module Infrastructure.Storage.ProviderConfigSpec (spec) where

import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Shared.Id (Id (..))
import Infrastructure.Storage.Local (StorageError (..))
import Infrastructure.Storage.Nas (NasProtocol (..), nasInput)
import Infrastructure.Storage.Registry
import Infrastructure.Storage.S3 (mkS3Config, s3Identity)
import Infrastructure.Storage.Sealed (openOriginal, sealOriginal)
import Support.TempDir (withTempDir)

import Domain.Storage qualified as S


spec :: Spec
spec = describe "provider config and sealed originals 9.12" $ do
    it "stores NAS and S3 connection settings locally, without credentials" $ do
        withTempDir \dir -> do
            createDirectoryIfMissing True (dir </> ".owl" </> "state")
            case (nasInput Smb "nas.example" "evidence", mkS3Config "http://example.com" "us-east-1" "bucket" "owl/") of
                (Right nas, Right s3) -> do
                    saveProviderConfig
                        dir
                        (S.identity nas)
                        (NasProviderConfig Smb "nas.example" "evidence" "/mnt/nas")
                        `shouldReturn` Right ()
                    saveProviderConfig dir (s3Identity s3) (S3ProviderConfig s3)
                        `shouldReturn` Right ()
                    loaded <- loadProviderConfigs dir
                    case loaded of
                        Left e -> expectationFailure (show e)
                        Right configs -> do
                            Map.lookup (S.storageIdentityText (S.identity nas)) configs
                                `shouldBe` Just (NasProviderConfig Smb "nas.example" "evidence" "/mnt/nas")
                            Map.lookup (S.storageIdentityText (s3Identity s3)) configs
                                `shouldBe` Just (S3ProviderConfig s3)
                    raw <- BS.readFile (providerConfigPath dir)
                    raw `shouldNotSatisfy` BS.isInfixOf "password"
                    raw `shouldNotSatisfy` BS.isInfixOf "secret"
                _ -> expectationFailure "config refused"
    it "a missing config file is empty; a corrupt one is a failure, not empty" $ do
        withTempDir \dir -> do
            loadProviderConfigs dir `shouldReturn` Right Map.empty
            createDirectoryIfMissing True (dir </> ".owl" </> "state")
            BS.writeFile (providerConfigPath dir) "not json"
            loadProviderConfigs dir `shouldReturn` Left ProviderFailure
    it "sealed originals round-trip only with the evidence key and identity" $ do
        let
            eek = BA.pack (replicate 32 9)
            evidence = Id (UUID.fromWords64 1 2)
            artifact = Id (UUID.fromWords64 3 4)
            other = Id (UUID.fromWords64 5 6)
        sealed <- sealOriginal (1, eek) evidence artifact "invoice bytes"
        case sealed of
            Nothing -> expectationFailure "seal failed"
            Just bytes -> do
                bytes `shouldNotSatisfy` BS.isInfixOf "invoice"
                openOriginal (\v -> pure (if v == 1 then Just eek else Nothing)) evidence artifact bytes
                    `shouldReturn` Just "invoice bytes"
                -- 別の証憑へ移し替えられない
                openOriginal (\_ -> pure (Just eek)) other artifact bytes
                    `shouldReturn` Nothing
                -- 鍵が違えば開けない
                openOriginal (\_ -> pure (Just (BA.pack (replicate 32 8)))) evidence artifact bytes
                    `shouldReturn` Nothing
                -- 改ざんを拒否する
                let
                    tampered = BS.init bytes <> BS.singleton (BS.last bytes + 1)
                openOriginal (\_ -> pure (Just eek)) evidence artifact tampered
                    `shouldReturn` Nothing
                openOriginal (\_ -> pure (Just eek)) evidence artifact "short"
                    `shouldReturn` Nothing
    it "identity text is the registry key" $ do
        case nasInput Nfs "nas.example" "evidence" of
            Right nas ->
                T.length (S.storageIdentityText (S.identity nas)) `shouldBe` 64
            Left e -> expectationFailure (T.unpack e)
