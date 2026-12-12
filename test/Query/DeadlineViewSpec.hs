module Query.DeadlineViewSpec (spec) where

import Test.Hspec

import Domain.Book.State (emptyBookState)
import Domain.Contract
import Domain.Deadline
import Domain.Event (DomainEvent (..))
import Query.DeadlineView (upcomingDeadlines)
import Support.Fixtures

import Domain.Book.State qualified as BookState


spec :: Spec
spec = do
    describe "FR-DLN-003 upcomingDeadlines" $ do
        it "空の帳簿では期限がない" $
            upcomingDeadlines (day 2026 1 1) (day 2027 12 31) [] emptyBookState `shouldBe` []
        it "契約イベントを反映した帳簿から支払予定を導出する" $ do
            let
                input =
                    ContractInput {
                        contractTitle = "クラウド利用料"
                        , contractKind = SubscriptionContract
                        , contractCounterparty = Nothing
                        , contractStartsOn = day 2026 4 1
                        , contractEndsOn = Nothing
                        , contractRenewal = ManualRenewal
                        , contractNoticeDays = 30
                        , contractPayment = Just (PaymentTerms (yen 3000) (BillingCycle 1) (day 2026 4 15))
                        , contractNote = Nothing
                        }
                events =
                    either (const []) id $
                        decide (ContractContext (const True)) (RegisterContract (mkId 1) input) emptyContracts
                state = foldl' BookState.applyEvent emptyBookState (map ContractEvent events)
                result = upcomingDeadlines (day 2026 4 1) (day 2026 6 30) [] state
            length events `shouldBe` 1
            map deadlineDueOn result `shouldBe` [day 2026 4 15, day 2026 5 15, day 2026 6 15]
            map deadlineAmount result `shouldBe` [Just (yen 3000), Just (yen 3000), Just (yen 3000)]
