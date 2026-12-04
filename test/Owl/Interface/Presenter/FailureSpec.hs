-- | プレゼンター：入力欄・ユースケース・保存の失敗の表示（NFR-SEC-007, E-STO-001/002/004）。
module Owl.Interface.Presenter.FailureSpec (spec) where

import Test.Hspec

import Data.UUID.Types qualified as UUID

import Owl.Application.Command.Env (Committed (..))
import Owl.Application.Command.Error (AppError (..))
import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Transaction.RecordTransaction
import Owl.Domain.Book (BookError (..))
import Owl.Domain.Shared.Id (Id (..))
import Owl.Infrastructure.TxStore (StoreError (..))
import Owl.Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Owl.Interface.Presenter.Failure
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))
import Owl.Interface.Session (Failure (..))
import Support.AppFixtures

import Owl.Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = do
    describe "presentFieldErrors" $
        it "names each unreadable field and what it accepts" $ do
            let
                notice = presentFieldErrors [FieldError "Date" NotADate, FieldError "Post" (NotOneOf ["yes", "no"])]
            noticeTone notice `shouldBe` Failed
            all (`mentions` notice) ["Date", "Post", "yes", "no"] `shouldBe` True

    describe "presentFailure" $ do
        it "NFR-SEC-007 names the rule the domain applied without the identifiers' full values" $ do
            let
                e = Id (UUID.fromWords64 0x0196000000007001 0x8000000000000001)
                notice =
                    presentFailure (Refused (Rejected [BookJournalError (Journal.HasActiveAdjustments e [e])]))
            noticeTone notice `shouldBe` Failed
            notice `shouldSatisfy` mentions "HasActiveAdjustments"
            notice `shouldNotSatisfy` mentions "0196"
        it "NFR-SEC-007 does not echo the text the domain received" $ do
            c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
            case recordTransaction (envOn 3) (committedState c) purchase {rtAmount = 0} of
                Left failure -> do
                    let
                        notice = presentFailure (Refused failure)
                    noticeTone notice `shouldBe` Failed
                    notice `shouldNotSatisfy` mentions "機材"
                Right _ -> expectationFailure "expected the zero amount to be refused"
        it "shows the request problems that tell the user what to fix" $
            presentFailure (Refused (InvalidRequest [UnknownAccountCode "9999"]))
                `shouldSatisfy` mentions "9999"
        it
            "E-STO-001 E-STO-002 E-STO-004 says how to recover when the book is locked, changed on disk or diverged" $ do
            presentFailure (NotSaved (Stale [] [])) `shouldSatisfy` mentions "reopen"
            presentFailure (NotSaved (Locked "tx")) `shouldSatisfy` mentions "again"
            presentFailure Diverged `shouldSatisfy` mentions "diverged"
            map (noticeTone . presentFailure) [NotSaved (Stale [] []), Diverged, Refused NothingToRecord]
                `shouldBe` replicate 3 Failed
