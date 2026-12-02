-- | 年次の締め（FR-CLS-017）。
module Owl.Application.Command.Closing.CloseYearSpec (spec) where

import Test.Hspec

import Data.Text qualified as T

import Owl.Application.Command.Closing.ClosePeriod (closePeriod)
import Owl.Application.Command.Closing.CloseYear
import Owl.Application.Command.Env
import Owl.Application.Command.Error (AppError (..))
import Owl.Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..), ClosePeriodResponse (..))
import Owl.Application.Port.Closing.CloseYear
import Owl.Application.Port.Resolve.Input (AckRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Shared.Check (checkId)
import Support.AppFixtures

import Owl.Domain.Closing qualified as Closing
import Owl.Domain.Period.FiscalYear qualified as FiscalYear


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
spec = describe "closeYear" $ do
    it "FR-CLS-017 closes a fiscal year whose months are all closed and adds the next fiscal year" $ do
        (s, _) <- monthsClosed 12
        c <-
            closedWithAcks (\acks -> closeYear (envOn 30) s (CloseYearRequest "FY2027" acks emptyCheckInputs))
        let
            later = committedState c
        close <-
            expectResolved (resolveClose (bookClosings later) (responseYearClose (committedResponse c)))
        (Closing.closeTarget <$> Closing.findClose close (bookClosings later))
            `shouldBe` Just (Closing.AnnualPeriod (FiscalYear.FiscalYearId "FY2027"))
        length (FiscalYear.fiscalYears (bookYears later)) `shouldBe` 2
        length (responseYearCloseReports (committedResponse c)) `shouldBe` 3
    it "FR-CLS-017 rejects a fiscal year with open months through the domain" $ do
        (s, _) <- monthsClosed 1
        let
            attempt acks = closeYear (envOn 30) s (CloseYearRequest "FY2027" acks emptyCheckInputs)
            acknowledged = case attempt [] of
                Left (Rejected [BookClosingError (Closing.Unacknowledged checks)]) ->
                    attempt [AckRequest (checkId c) "確認済み" | c <- checks]
                other -> other
        acknowledged
            `shouldSatisfy` \case
                Left (Rejected [BookClosingError (Closing.YearHasOpenPeriods open)]) -> length open == 11
                _ -> False
