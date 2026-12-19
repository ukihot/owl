-- | 拠点の登録（FR-MST-001）。
module Application.Command.Master.RegisterOfficeSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Env
import Application.Command.Master.RegisterOffice
import Application.Port.Master.RegisterOffice
import Application.Port.Resolve.Input (OfficeRequest (..))
import Application.Port.Resolve.Reference (resolveOffice)
import Domain.Book (bookOffices)
import Domain.Master.Office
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
