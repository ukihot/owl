-- | 一つの Tx への原子的なまとめ（NFR-REL-001, INV-014）。
module Owl.Application.Command.RunSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Owl.Application.Command.Env
import Owl.Application.Command.Error (AppError (..))
import Owl.Application.Command.Run
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Transaction.RecordTransaction
import Owl.Domain.Book
import Owl.Domain.Period.FiscalYear (PeriodCommand (..), PeriodError (..))
import Support.AppFixtures


spec :: Spec
spec = describe "commitCommands" $ do
    it "chains the new transaction to the current head" $ do
        s <- bookCreated
        c <- expectCommitted (recordTransaction (envOn 2) s purchase)
        txLink (committedTx c) `shouldBe` maybe Genesis Follows (bookHead s)
        bookHead (committedState c) `shouldBe` Just (txId (committedTx c))
    it "takes the transaction id from the id supply, never reusing one" $ do
        s <- bookCreated
        a <- expectCommitted (recordTransaction (envOn 2) s purchase)
        b <-
            expectCommitted (recordTransaction (envOn 3) (committedState a) purchase {rtDescription = "二台目"})
        txId (committedTx a) `shouldNotBe` txId (committedTx b)
    it "decides later commands against the provisional state of earlier ones" $ do
        s <- bookCreated
        commitCommands (envOn 2) s (nextYear :| [nextYear]) `shouldSatisfy` \case
            Left (Rejected es) -> any (\case BookPeriodError (Overlaps _) -> True; _ -> False) es
            _ -> False
    it "is all-or-nothing: a rejected later command leaves nothing to commit" $ do
        s <- bookCreated
        commitCommands (envOn 2) s (nextYear :| [nextYear]) `shouldSatisfy` isRejected
    it "commits several commands as one transaction" $ do
        s <- bookCreated
        c <- expectCommitted (commitCommands (envOn 2) s (nextYear :| [yearAfter]))
        length (committedEvents c) `shouldBe` 2
    it "the domain rejects any command before the book exists" $
        commitCommands (envOn 2) emptyBookState (nextYear :| []) `shouldBe` Left (Rejected [BookNotCreated])
    it "a request needing the chart fails to resolve before the book exists" $
        requestErrors (recordTransaction (envOn 2) emptyBookState purchase)
            `shouldBe` [UnknownAccountCode "1111", UnknownAccountCode "2012"]
    where
        nextYear = WritePeriod (AddFiscalYear (read "2028-01-01") (read "2028-12-31"))
        yearAfter = WritePeriod (AddFiscalYear (read "2029-01-01") (read "2029-12-31"))
