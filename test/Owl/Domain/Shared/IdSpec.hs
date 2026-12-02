module Owl.Domain.Shared.IdSpec (spec) where

import Test.Hspec
import Test.QuickCheck

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Owl.Domain.Shared.Id


uuid :: UUID.UUID
uuid = UUID.fromWords64 0x0195a3e81b2c7d40 0x8e6f9a1bf03d9a1c


spec :: Spec
spec = do
    describe "5.2 display form" $ do
        it "shows prefix and last 8 hex digits" $
            displayId (Id uuid :: Id 'KJournal) `shouldBe` "JE-f03d9a1c"
        it "uses the kind's prefix" $ do
            displayId (Id uuid :: Id 'KDecision) `shouldBe` "DEC-f03d9a1c"
            displayId (Id uuid :: Id 'KAccount) `shouldBe` "AC-f03d9a1c"

    describe "5.2 NFR-SEC-004 parseId" $ do
        it "parses a canonical UUID" $
            parseId (UUID.toText uuid) `shouldBe` Just (Id uuid :: Id 'KJournal)
        it "rejects garbage" $ (parseId "not-a-uuid" :: Maybe (Id 'KJournal)) `shouldBe` Nothing
        it "rejects empty" $ (parseId "" :: Maybe (Id 'KJournal)) `shouldBe` Nothing
        it "rejects path traversal" $
            (parseId "../../etc/passwd" :: Maybe (Id 'KJournal)) `shouldBe` Nothing
        it "rejects a UUID with trailing path" $
            (parseId (UUID.toText uuid <> "/x") :: Maybe (Id 'KJournal)) `shouldBe` Nothing
        it "rejects the short display form (not a canonical id)" $
            (parseId "JE-f03d9a1c" :: Maybe (Id 'KJournal)) `shouldBe` Nothing
        it "property: round-trips any UUID" $ property $ \a b ->
            let u = UUID.fromWords64 a b in parseId (UUID.toText u) === Just (Id u :: Id 'KFact)
        it "property: display suffix is always 8 lowercase hex chars" $ property $ \a b ->
            let
                s = T.drop 3 (displayId (Id (UUID.fromWords64 a b) :: Id 'KJournal))
            in
                T.length s === 8 .&&. T.all (`elem` ("0123456789abcdef" :: String)) s
