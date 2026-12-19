-- | 拠点の閉鎖（FR-MST-001, MS1, MS2）。
module Application.Command.Master.CloseOfficeSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Env
import Application.Command.Master.CloseOffice
import Application.Port.Master.CloseOffice
import Application.Port.Resolve.Error (RequestError (..))
import Domain.Book (bookOffices)
import Domain.Master.Office (closedOn, findAllOffices, isOpen)
import Support.AppFixtures


spec :: Spec
spec = describe "closeOffice" $ do
    it "MS1 closes the primary office and moves the primary office to the successor in one transaction" $ do
        (s, branch) <- withBranchOffice
        let
            head0 = primaryOffice s
        c <-
            expectCommitted
                (closeOffice (envOn 3) s (CloseOfficeRequest head0 (fromGregorian 2027 6 30) (Just branch) "移転"))
        primaryOffice (committedState c) `shouldBe` branch
        map closedOn (filter (not . isOpen) (findAllOffices (bookOffices (committedState c))))
            `shouldBe` [Just (fromGregorian 2027 6 30)]
    it "MS1 rejects closing the only office through the domain" $ do
        s <- bookCreated
        closeOffice
            (envOn 2)
            s
            (CloseOfficeRequest (primaryOffice s) (fromGregorian 2027 6 30) Nothing "廃業")
            `shouldSatisfy` isRejected
    it "reports an unknown successor and an empty reason at once" $ do
        s <- bookCreated
        requestErrors
            ( closeOffice
                (envOn 2)
                s
                (CloseOfficeRequest (primaryOffice s) (fromGregorian 2027 6 30) (Just "OFF-00000000") "")
            )
            `shouldBe` [UnknownReference "OFF-00000000", EmptyReason "reason"]
