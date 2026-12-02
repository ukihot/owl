-- | 月次の締め（FR-CLS-001〜005）。
module Owl.Application.Command.Closing.ClosePeriodSpec (spec) where

import Test.Hspec

import Data.Text qualified as T

import Owl.Application.Command.Closing.ClosePeriod
import Owl.Application.Command.Env
import Owl.Application.Command.Error (AppError (..))
import Owl.Application.Port.Closing.ClosePeriod
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (AckRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Closing (ClosingError (..))
import Owl.Domain.Period.FiscalYear (PeriodId (..))
import Owl.Domain.Shared.Check (checkId)
import Support.AppFixtures

import Owl.Domain.Closing qualified as Closing
import Owl.Domain.Reporting qualified as Report


-- | 1 月から n 月までを順に締めた帳簿と、各月の締めの正式な ID。
monthsClosed :: Int -> IO (BookState, [Closing.CloseId])
monthsClosed n = go (1 :: Int) [] =<< bookCreated
    where
        go m ids s
            | m > n = pure (s, reverse ids)
            | otherwise = do
                c <-
                    closedWithAcks
                        ( \acks ->
                            closePeriod (envOn (fromIntegral (10 + m))) s (ClosePeriodRequest (month m) acks emptyCheckInputs)
                        )
                i <-
                    expectResolved
                        (resolveClose (bookClosings (committedState c)) (responseClose (committedResponse c)))
                go (m + 1) (i : ids) (committedState c)
        month m = "2027-" <> (if m < 10 then "0" else "") <> T.pack (show m)


spec :: Spec
spec = describe "closePeriod" $ do
    it "FR-CLS-003 rejects a close until every warning is acknowledged, naming the checks" $ do
        s <- bookCreated
        closePeriod (envOn 2) s (ClosePeriodRequest "2027-01" [] emptyCheckInputs)
            `shouldSatisfy` \case Left (Rejected [BookClosingError (Unacknowledged checks)]) -> not (null checks); _ -> False
    it
        "FR-CLS-001 FR-CLS-005 closes the month with the acknowledgements and finalizes the three reports"
        $ do
            (s, ids) <- monthsClosed 1
            close <- firstOf ids
            let
                closed = Closing.findClose close (bookClosings s)
            (Closing.closeStatus <$> closed) `shouldBe` Just Closing.Active
            ( map (fmap Report.finalizedKind . (`Report.findReport` bookReports s))
                    <$> (Closing.closeReports <$> closed)
                )
                `shouldBe` Just [Just Report.TrialBalance, Just Report.BalanceSheet, Just Report.IncomeStatement]
            (not . null . Closing.closeAcknowledgements <$> closed) `shouldBe` Just True
    it "FR-CLS-002 rejects skipping an open month through the domain" $ do
        s <- bookCreated
        closedWithAcks'
            (\acks -> closePeriod (envOn 2) s (ClosePeriodRequest "2027-02" acks emptyCheckInputs))
            `shouldSatisfy` \case
                Left (Rejected errors) -> BookClosingError (PreviousPeriodOpen (PeriodId "2027-01")) `elem` errors
                _ -> False
    it "rejects an acknowledgement without a reason before reaching the domain" $ do
        s <- bookCreated
        requestErrors
            (closePeriod (envOn 2) s (ClosePeriodRequest "2027-01" [AckRequest "CHK-INT-04" ""] emptyCheckInputs))
            `shouldBe` [EmptyReason "reason"]
    where
        -- 承認を付けても拒否されることを確かめる（承認以外の理由で拒否される）
        closedWithAcks' attempt = case attempt [] of
            Left (Rejected [BookClosingError (Unacknowledged checks)]) -> attempt [AckRequest (checkId c) "確認済み" | c <- checks]
            other -> other
