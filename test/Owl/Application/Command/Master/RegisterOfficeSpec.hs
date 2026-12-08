-- | 事業所の登録（FR-MST-001）。
module Owl.Application.Command.Master.RegisterOfficeSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Master.RegisterOffice
import Owl.Application.Port.Master.RegisterOffice
import Owl.Application.Port.Resolve.Input (OfficeRequest (..))
import Owl.Application.Port.Resolve.Reference (resolveOffice)
import Owl.Domain.Book (bookOffices)
import Owl.Domain.Office
    ( findOffice
    , findPrimaryOffice
    , isPrimary
    , officeContent
    , officeId
    , officeName
    )
import Support.AppFixtures


branch :: OfficeRequest
branch = OfficeRequest "大阪支店" Nothing "大阪府大阪市北区1-1" (fromGregorian 2027 4 1)


spec :: Spec
spec = describe "registerOffice" $ do
    it "FR-MST-001 registers an office that is not primary and responds with its id" $ do
        s <- bookCreated
        c <- expectCommitted (registerOffice (envOn 2) s (RegisterOfficeRequest branch))
        let
            offices = bookOffices (committedState c)
            found =
                either
                    (const Nothing)
                    (`findOffice` offices)
                    (resolveOffice offices (responseOffice (committedResponse c)))
        fmap (officeName . officeContent) found `shouldBe` Just "大阪支店"
        fmap isPrimary found `shouldBe` Just False
        fmap officeId (findPrimaryOffice offices)
            `shouldBe` fmap officeId (findPrimaryOffice (bookOffices s))
    it "rejects a blank name through the domain" $ do
        s <- bookCreated
        registerOffice (envOn 2) s (RegisterOfficeRequest branch {orName = " "}) `shouldSatisfy` isRejected
