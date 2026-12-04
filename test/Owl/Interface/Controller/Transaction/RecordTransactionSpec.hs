-- | コントローラー：単純な取引の入力欄からリクエストへの詰め替え（要件 7.1）。
module Owl.Interface.Controller.Transaction.RecordTransactionSpec (spec) where

import Data.List (nub)
import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Owl.Application.Port.Transaction.RecordTransaction
import Owl.Domain.Fact (FactKind (..))
import Owl.Domain.Policy (Treatment (..))
import Owl.Interface.Catalog.Token (factKindTokens, treatmentTokens)
import Owl.Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Owl.Interface.Controller.Transaction.RecordTransaction
import Support.AppFixtures


today :: Day
today = fromGregorian 2027 3 1


spec :: Spec
spec = describe "transactionRequest" $ do
    it "7.1 fills the request from the form" $
        transactionRequest (filled (transactionFields today) purchaseTyped) `shouldBe` Right purchase
    it "starts on today with an expense posted at once" $
        map (`lookup` transactionFields today) [DateField, TreatmentField, PostField]
            `shouldBe` [Just "2027-03-01", Just "expense", Just "yes"]
    it "leaves blank optional fields out and keeps a draft when not posting" $
        transactionRequest
            ( filled
                (transactionFields today)
                (purchaseTyped <> [(CounterpartyField, "  "), (ReasonField, ""), (PostField, "no")])
            )
            `shouldBe` Right purchase {rtCounterparty = Nothing, rtReason = Nothing, rtPost = False}
    it "leaves the judgement of a zero amount to the domain" $
        rtAmount
            <$> transactionRequest (filled (transactionFields today) (purchaseTyped <> [(AmountField, "0")]))
            `shouldBe` Right 0
    it "accepts an amount beyond Int64" $
        rtAmount
            <$> transactionRequest
                (filled (transactionFields today) (purchaseTyped <> [(AmountField, "18,446,744,073,709,551,616")]))
            `shouldBe` Right 18446744073709551616
    it "rejects unreadable amounts, dates and choices" $
        transactionRequest
            ( filled
                (transactionFields today)
                ( purchaseTyped
                    <> [ (KindField, "gift")
                       , (DateField, "2027-02-30")
                       , (AmountField, "-5")
                       , (TreatmentField, "")
                       , (PostField, "maybe")
                       ]
                )
            )
            `shouldBe` Left
                [ FieldError KindField (NotOneOf (map fst factKindTokens))
                , FieldError DateField NotADate
                , FieldError AmountField NotAnAmount
                , FieldError TreatmentField Missing
                , FieldError PostField (NotOneOf ["yes", "no"])
                ]
    it "rejects amounts with decimals or letters" $
        map
            (\a -> transactionRequest (filled (transactionFields today) (purchaseTyped <> [(AmountField, a)])))
            ["1.5", "100円", "1,00a"]
            `shouldBe` replicate 3 (Left [FieldError AmountField NotAnAmount])
    it "names each fact kind and treatment once" $ do
        map snd factKindTokens
            `shouldBe` [ Sale
                       , Purchase
                       , Receipt
                       , Payment
                       , ResourceAcquisition
                       , ResourceDisposal
                       , Borrowing
                       , Repayment
                       , Transfer
                       , CapitalContribution
                       , OwnerContribution
                       , OwnerDrawing
                       , Return
                       , Refund
                       ]
        map snd treatmentTokens
            `shouldBe` [ Expense
                       , CapitalizePPE
                       , RecognizePayable
                       , RecognizeReceivable
                       , RecognizeRevenue
                       , SettleOpenItem
                       , TransferFunds
                       , OwnerEquity
                       , Borrow
                       , Repay
                       , NoEntry
                       , Depreciate
                       , Dispose
                       ]
        nub (map fst factKindTokens <> map fst treatmentTokens)
            `shouldBe` map fst factKindTokens <> map fst treatmentTokens
