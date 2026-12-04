-- | 後発事象の日付の関係（FR-RPT-027）。
module Owl.Query.SubsequentEventViewSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Reporting.ApproveReport (approveReport)
import Owl.Application.Command.Reporting.FinalizeReport (finalizeReport)
import Owl.Application.Port.Reporting.ApproveReport (ApproveReportRequest (..))
import Owl.Application.Port.Reporting.FinalizeReport
import Owl.Application.Port.Resolve.Reference (resolveFact, resolveReport)
import Owl.Domain.Book (BookState, bookFacts, bookReports)
import Owl.Domain.Reporting (ReportBasis (..), ReportId, ReportKind (..))
import Owl.Query.SubsequentEventView
import Support.AppFixtures


finalized :: ReportKind -> BookState -> IO (Committed FinalizeReportResponse, ReportId)
finalized kind s = do
    c <-
        expectCommitted
            ( finalizeReport
                (envOn 4)
                s
                (FinalizeReportRequest kind (AsOf (fromGregorian 2027 1 31)) PostedOnly Nothing [] Nothing)
            )
    i <-
        expectResolved
            (resolveReport (bookReports (committedState c)) (responseReport (committedResponse c)))
    pure (c, i)


spec :: Spec
spec = describe "subsequentEvents" $ do
    it
        "FR-RPT-027 lists facts that occurred between the balance sheet date and the approval without classifying them"
        $ do
            sc <- scenario
            purchaseFact <- expectResolved (resolveFact (bookFacts (scState sc)) (scPurchaseFact sc))
            (frozen, i) <- finalized BalanceSheet (scState sc)
            subsequentEvents i (committedState frozen)
                `shouldSatisfy` \case
                    Right view ->
                        approvedOn view == Nothing
                            && OccurredAfter purchaseFact (fromGregorian 2027 2 10) `elem` subsequent view
                    Left _ -> False
            approved <-
                expectCommitted
                    ( approveReport
                        (envOn 5)
                        (committedState frozen)
                        (ApproveReportRequest (responseReport (committedResponse frozen)) (fromGregorian 2027 2 15))
                    )
            case subsequentEvents i (committedState approved) of
                Right view -> do
                    balanceSheetDate view `shouldBe` fromGregorian 2027 1 31
                    approvedOn view `shouldBe` Just (fromGregorian 2027 2 15)
                    subsequent view `shouldBe` [OccurredAfter purchaseFact (fromGregorian 2027 2 10)]
                Left e -> expectationFailure (show e)
    it "rejects a report without a balance sheet" $ do
        sc <- scenario
        (frozen, i) <- finalized TrialBalance (scState sc)
        subsequentEvents i (committedState frozen) `shouldBe` Left (NotABalanceSheet i)
