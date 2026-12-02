-- | 締めの再開（FR-CLS-018）。
module Owl.Application.Command.Closing.ReopenCloseSpec (spec) where

import Test.Hspec

import Data.Text qualified as T

import Owl.Application.Command.Closing.ClosePeriod (closePeriod)
import Owl.Application.Command.Closing.ReopenClose
import Owl.Application.Command.Env
import Owl.Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..), ClosePeriodResponse (..))
import Owl.Application.Port.Closing.ReopenClose
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Closing qualified as Closing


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
spec = describe "reopenClose" $ do
    it "FR-CLS-018 reopens the latest close with the reason and keeps its reports" $ do
        (s, ids) <- monthsClosed 2
        case ids of
            [_, february] -> do
                c <-
                    expectCommitted
                        (reopenClose (envOn 30) s (ReopenCloseRequest (displayCloseIn (bookClosings s) february) "2 月の仕訳漏れ"))
                let
                    reopened = Closing.findClose february (bookClosings (committedState c))
                (Closing.closeStatus <$> reopened) `shouldSatisfy` \case Just (Closing.Reopened _) -> True; _ -> False
                (length . Closing.closeReports <$> reopened) `shouldBe` Just 3
            _ -> expectationFailure "expected two closes"
    it "FR-CLS-018 rejects reopening a month before a later closed month through the domain" $ do
        (s, ids) <- monthsClosed 2
        january <- firstOf ids
        reopenClose (envOn 30) s (ReopenCloseRequest (displayCloseIn (bookClosings s) january) "訂正")
            `shouldSatisfy` isRejected
    it "reports an unknown close and an empty reason at once" $ do
        s <- bookCreated
        requestErrors (reopenClose (envOn 2) s (ReopenCloseRequest "CLS-00000000" ""))
            `shouldBe` [UnknownReference "CLS-00000000", EmptyReason "reason"]
