-- | コントローラー：帳簿の作成の入力欄からリクエストへの詰め替え（UC-001）。
module Owl.Interface.Controller.Book.CreateBookSpec (spec) where

import Data.Maybe (isJust)
import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Owl.Application.Command.Env (Committed (..))
import Owl.Application.Port.Book.CreateBook
import Owl.Domain.Book (bookIdentity, emptyBookState)
import Owl.Domain.Book.Settings (EntityKind (..))
import Owl.Interface.Controller.Book.CreateBook
import Owl.Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Support.AppFixtures


today :: Day
today = fromGregorian 2027 3 1


spec :: Spec
spec = describe "bookRequest" $ do
    it "UC-001 fills the request from the form, defaulting to the calendar year of today" $
        bookRequest
            ( filled
                (bookFields today)
                [ (BookNameField, "my-business")
                , (EntityNameField, "山田商店")
                , (OfficeNameField, "本店")
                , (OfficePostalCodeField, "100-0001")
                , (OfficeAddressField, "東京都千代田区千代田1-1")
                ]
            )
            `shouldBe` Right createRequest
    it "UC-001 hands the request to the use case, which creates the book" $ do
        useCase <-
            either
                (fail . show)
                pure
                ( bookUseCase
                    ( filled
                        (bookFields today)
                        [ (BookNameField, "shop")
                        , (EntityNameField, "x")
                        , (OfficeNameField, "本店")
                        , (OfficeAddressField, "東京")
                        ]
                    )
                )
        c <- expectCommitted (useCase (envOn 1) emptyBookState)
        bookIdentity (committedState c) `shouldSatisfy` isJust
    it "collects every unreadable field instead of stopping at the first" $
        bookRequest
            ( filled
                (bookFields today)
                [(EntityKindField, "company"), (YearStartField, "2027/01/01"), (YearEndField, " ")]
            )
            `shouldBe` Left
                [ FieldError EntityKindField (NotOneOf ["sole-proprietor", "corporation", "individual"])
                , FieldError YearStartField NotADate
                , FieldError YearEndField Missing
                ]
    it "reports a field that is not on the form as missing" $
        bookRequest (Map.delete YearEndField (filled (bookFields today) []))
            `shouldBe` Left [FieldError YearEndField Missing]
    it "accepts every entity kind" $
        map
            (\name -> cbEntityKind <$> bookRequest (filled (bookFields today) [(EntityKindField, name)]))
            ["sole-proprietor", "corporation", "individual"]
            `shouldBe` map Right [SoleProprietor, Corporation, Individual]
