-- | 端末の Peer ID（設計書 9.9.4）：一度作ったら変わらない。読めなければ作り直さずに知らせる。
module Owl.Infrastructure.DeviceSpec (spec) where

import Data.Word (Word32)
import System.FilePath ((</>))
import Test.Hspec

import Data.UUID.Types qualified as UUID

import Owl.Infrastructure.Device
import Support.TempDir (withTempDir)


-- | UUID の版（time_hi_and_version の上位 4 ビット）。
version :: UUID.UUID -> Word32
version u = let (_, w, _, _) = UUID.toWords u in w `div` 4096 `mod` 16


spec :: Spec
spec = describe "loadPeerId" $ do
    it "creates a UUIDv7 once and returns the same one afterwards" $
        withTempDir \dir -> do
            let
                file = dir </> "owl" </> "device-id"
            first <- loadPeerId file
            second <- loadPeerId file
            first `shouldBe` second
            either (const Nothing) (Just . version) first `shouldBe` Just 7
    it "NFR-REL-005 does not replace an unreadable identity, because peers know this device by it" $
        withTempDir \dir -> do
            let
                file = dir </> "device-id"
            writeFile file "not a uuid\n"
            loadPeerId file `shouldReturn` Left (DeviceIdUnreadable file)
            readFile file >>= (`shouldBe` "not a uuid\n")
    it "says where it could not write" $
        withTempDir \dir -> do
            let
                blocked = dir </> "file"
            writeFile blocked ""
            loadPeerId (blocked </> "device-id")
                `shouldReturn` Left (DeviceIdNotSaved (blocked </> "device-id"))
