-- | 当期訂正と再開訂正の区別（K11, FR-COR-013）。
module Query.CorrectionViewSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Data.Word (Word64)
import Test.Hspec

import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Closing.ReopenClose (reopenClose)
import Application.Command.Env
import Application.Command.Journal.ReverseJournal (reverseJournal)
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..), ClosePeriodResponse (..))
import Application.Port.Closing.ReopenClose (ReopenCloseRequest (..))
import Application.Port.Journal.ReverseJournal
    ( ReverseJournalRequest (..)
    , ReverseJournalResponse (..)
    )
import Application.Port.Resolve.Reference
    ( displayCloseIn
    , displayEntryIn
    , resolveClose
    , resolveEntry
    )
import Domain.Book (BookState, bookClosings, bookLedger, emptyCheckInputs)
import Domain.Ledger.Journal (EntryId)
import Domain.Period.FiscalYear (PeriodId (..))
import Query.CorrectionView
import Support.AppFixtures
import Support.Fixtures (reason)


-- | 反対仕訳を記録し、その正式な ID を返す。
reversed :: Word64 -> BookState -> EntryId -> Integer -> IO (BookState, EntryId)
reversed seed s target d = do
    c <-
        expectCommitted
            ( reverseJournal
                (envOn seed)
                s
                ( ReverseJournalRequest
                    (displayEntryIn (bookLedger s) target)
                    (fromGregorian 2027 (fromInteger (d `div` 100)) (fromInteger (d `mod` 100)))
                    "誤り"
                    False
                )
            )
    i <-
        expectResolved
            (resolveEntry (bookLedger (committedState c)) (responseReversal (committedResponse c)))
    pure (committedState c, i)


spec :: Spec
spec = describe "correctionTiming" $ do
    it "K11 shows a correction in an open period as ordinary" $ do
        sc <- scenario
        purchaseEntry <- expectResolved (resolveEntry (bookLedger (scState sc)) (scPurchase sc))
        (s, reversal) <- reversed 20 (scState sc) purchaseEntry 220
        correctionTiming s reversal `shouldBe` Just InOpenPeriod
        correctionTiming s purchaseEntry `shouldBe` Nothing
    it "K11 FR-COR-013 distinguishes a later-period correction from a correction after reopening" $ do
        sc <- scenario
        purchaseEntry <- expectResolved (resolveEntry (bookLedger (scState sc)) (scPurchase sc))
        paymentEntry <- expectResolved (resolveEntry (bookLedger (scState sc)) (scPayment sc))
        january <-
            closedWithAcks
                (\acks -> closePeriod (envOn 11) (scState sc) (ClosePeriodRequest "2027-01" acks emptyCheckInputs))
        february <-
            closedWithAcks
                ( \acks ->
                    closePeriod (envOn 12) (committedState january) (ClosePeriodRequest "2027-02" acks emptyCheckInputs)
                )
        let
            closed = committedState february
        close <-
            expectResolved (resolveClose (bookClosings closed) (responseClose (committedResponse february)))
        (later, inMarch) <- reversed 20 closed purchaseEntry 305
        correctionTiming later inMarch `shouldBe` Just (PriorPeriodCorrection (PeriodId "2027-02"))
        reopened <-
            expectCommitted
                ( reopenClose
                    (envOn 13)
                    later
                    (ReopenCloseRequest (displayCloseIn (bookClosings later) close) "支払の誤り")
                )
        (afterReopen, inFebruary) <- reversed 21 (committedState reopened) paymentEntry 228
        correctionTiming afterReopen inFebruary `shouldBe` Just (ReopenedCorrection close (reason "支払の誤り"))
