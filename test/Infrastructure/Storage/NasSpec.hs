{- | NAS（SMB・NFS）の Storage Provider（設計書 6.21.3・9.12.1、Phase 13 T13-02）。
実 NAS は使わず、フォルダと識別マーカーで確かめる。
-}
module Infrastructure.Storage.NasSpec (spec) where

import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.FilePath ((</>))
import Test.Hspec

import Data.Text qualified as T

import Infrastructure.Storage.Local (StorageError (..))
import Infrastructure.Storage.Nas
import Support.TempDir (withTempDir)

import Domain.Storage qualified as S


spec :: Spec
spec = describe "NAS Storage Provider 9.12" $ do
    it "ST6 identity is server and share, not the mount path" $ do
        case (nasInput Smb "nas.example" "evidence", nasInput Smb "NAS.example" "evidence") of
            (Right a, Right b) -> do
                S.identity a `shouldBe` S.identity b
                S.providerType a `shouldBe` S.NetworkFilesystem
                S.storageIdentityText (S.identity a)
                    `shouldNotSatisfy` T.isInfixOf "nas.example"
            _ -> expectationFailure "nas input refused"
        case (nasInput Smb "nas.example" "evidence", nasInput Nfs "nas.example" "evidence") of
            (Right a, Right b) -> S.identity a `shouldNotBe` S.identity b
            _ -> expectationFailure "nas input refused"
        case (nasInput Smb "nas.example" "evidence", nasInput Smb "nas.example" "other") of
            (Right a, Right b) -> S.identity a `shouldNotBe` S.identity b
            _ -> expectationFailure "nas input refused"
    it "ST1 refuses credentials and paths in server or share" $ do
        mapM_
            ( \(server, share) ->
                nasInput Smb server share `shouldSatisfy` either (const True) (const False)
            )
            [ ("user:pass@nas", "evidence")
            , ("nas/example", "evidence")
            , ("", "evidence")
            , ("nas", "")
            , ("nas", "../escape")
            , ("nas", "a/b")
            , ("nas", "password-share")
            ]
    it "marker proves the mounted folder is the registered share" $ do
        withTempDir \dir -> do
            case nasInput Smb "nas.example" "evidence" of
                Left e -> expectationFailure (T.unpack e)
                Right input -> do
                    checkMarker dir (S.identity input) `shouldReturn` False
                    writeMarker dir (S.identity input) `shouldReturn` Right ()
                    checkMarker dir (S.identity input) `shouldReturn` True
                    case nasInput Smb "nas.example" "other" of
                        Right other ->
                            checkMarker dir (S.identity other) `shouldReturn` False
                        Left e -> expectationFailure (T.unpack e)
                    -- 別の識別情報で上書きしない
                    case nasInput Smb "nas.example" "other" of
                        Right other ->
                            writeMarker dir (S.identity other)
                                `shouldReturn` Left ProviderUnreachable
                        Left e -> expectationFailure (T.unpack e)
    it "marker in a missing folder is unreachable, not created" $ do
        withTempDir \dir -> do
            let
                missing = dir </> "not-mounted"
            case nasInput Nfs "nas.example" "evidence" of
                Left e -> expectationFailure (T.unpack e)
                Right input -> do
                    writeMarker missing (S.identity input)
                        `shouldReturn` Left ProviderUnreachable
                    checkMarker missing (S.identity input) `shouldReturn` False
            createDirectoryIfMissing True missing
            removeDirectoryRecursive missing
