-- | 事業所の変更（FR-MST-001, MS3）。
module Owl.Application.Command.Master.ChangeOfficeSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Master.ChangeOffice
import Owl.Application.Port.Master.ChangeOffice
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (OfficeRequest (..))
import Owl.Domain.Book (bookOffices)
import Owl.Domain.Office (findPrimaryOffice, officeContent, officeId, officeName)
import Support.AppFixtures


moved :: OfficeRequest
moved = OfficeRequest "本店" (Just "150-0001") "東京都渋谷区神宮前1-1" (fromGregorian 2027 1 1)


spec :: Spec
spec = describe "changeOffice" $ do
    it "MS3 changes the address while keeping the office id" $ do
        s <- bookCreated
        c <- expectCommitted (changeOffice (envOn 2) s (ChangeOfficeRequest (primaryOffice s) moved "移転"))
        let
            primary = findPrimaryOffice (bookOffices (committedState c))
        fmap officeId primary `shouldBe` fmap officeId (findPrimaryOffice (bookOffices s))
        fmap (officeName . officeContent) primary `shouldBe` Just "本店"
        fmap officeContent primary `shouldNotBe` fmap officeContent (findPrimaryOffice (bookOffices s))
    it "reports an unknown office and an empty reason at once" $ do
        s <- bookCreated
        requestErrors (changeOffice (envOn 2) s (ChangeOfficeRequest "OFF-00000000" moved " "))
            `shouldBe` [UnknownReference "OFF-00000000", EmptyReason "reason"]
    it "rejects a blank address through the domain" $ do
        s <- bookCreated
        changeOffice (envOn 2) s (ChangeOfficeRequest (primaryOffice s) moved {orAddress = ""} "移転")
            `shouldSatisfy` isRejected
