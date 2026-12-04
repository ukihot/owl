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
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Catalog.Transaction.RecordTransaction (transactionFieldLabel)
import Owl.Interface.Controller.Form (FieldError (..), FieldProblem (..))
import Owl.Interface.Controller.Transaction.RecordTransaction (TransactionField (..))
import Owl.Interface.Presenter.Failure
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))
import Owl.Interface.Session (Failure (..))
import Support.AppFixtures

import Owl.Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = do
    describe "presentFieldErrors" $ do
        it "names each unreadable field and what it accepts" $ do
            let
                notice =
                    presentFieldErrors
                        English
                        (transactionFieldLabel English)
                        [FieldError DateField NotADate, FieldError PostField (NotOneOf ["yes", "no"])]
            noticeTone notice `shouldBe` Failed
            all (`mentions` notice) ["Date", "Post", "yes", "no"] `shouldBe` True
        it "UX-019 names the fields in Japanese but keeps the words to type as they are" $ do
            let
                notice =
                    presentFieldErrors
                        Japanese
                        (transactionFieldLabel Japanese)
                        [FieldError DateField NotADate, FieldError PostField (NotOneOf ["yes", "no"])]
            all (`mentions` notice) ["日付", "確定する", "yes", "no"] `shouldBe` True
            notice `shouldNotSatisfy` mentions "Date"

    describe "presentFailure" $ do
        it "NFR-SEC-007 names the rule the domain applied without the identifiers' full values" $ do
            let
                e = Id (UUID.fromWords64 0x0196000000007001 0x8000000000000001)
                notice =
                    presentFailure English (Refused (Rejected [BookJournalError (Journal.HasActiveAdjustments e [e])]))
            noticeTone notice `shouldBe` Failed
            notice `shouldSatisfy` mentions "HasActiveAdjustments"
            notice `shouldNotSatisfy` mentions "0196"
        it "NFR-SEC-007 does not echo the text the domain received" $ do
            c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
            case recordTransaction (envOn 3) (committedState c) purchase {rtAmount = 0} of
                Left failure -> do
                    let
                        notice = presentFailure English (Refused failure)
                    noticeTone notice `shouldBe` Failed
                    notice `shouldNotSatisfy` mentions "機材"
                Right _ -> expectationFailure "expected the zero amount to be refused"
        it "shows the request problems that tell the user what to fix" $
            presentFailure English (Refused (InvalidRequest [UnknownAccountCode "9999"]))
                `shouldSatisfy` mentions "9999"
        it
            "E-STO-001 E-STO-002 E-STO-004 says how to recover when the book is locked, changed on disk or diverged"
            $ do
                presentFailure English (NotSaved (Stale [] [])) `shouldSatisfy` mentions "reopen"
                presentFailure English (NotSaved (Locked "tx")) `shouldSatisfy` mentions "again"
                presentFailure English Diverged `shouldSatisfy` mentions "diverged"
                map
                    (noticeTone . presentFailure English)
                    [NotSaved (Stale [] []), Diverged, Refused NothingToRecord]
                    `shouldBe` replicate 3 Failed
        it "UX-019 explains a failure in Japanese when chosen" $
            presentFailure Japanese Diverged `shouldSatisfy` mentions "分岐"
