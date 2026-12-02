-- | 減価償却の計算と償却仕訳の生成（FR-AST-005）。
module Owl.Application.Command.Asset.RunDepreciationSpec (spec) where

import Test.Hspec

import Owl.Application.Command.Asset.RunDepreciation
import Owl.Application.Command.Env
import Owl.Application.Command.Error (AppError (..))
import Owl.Application.Port.Asset.RunDepreciation
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Support.AppFixtures

import Owl.Domain.Ledger.Journal qualified as Journal


march :: Bool -> RunDepreciationRequest
march = RunDepreciationRequest "2027-03" (read "2027-03-31")


entryStatuses :: BookState -> RunDepreciationResponse -> IO [Journal.EntryStatus]
entryStatuses s response = do
    entries <-
        traverse
            (expectResolved . resolveEntry (bookLedger s) . depreciationEntry)
            (responseDepreciations response)
    pure [Journal.entryStatus e | Just e <- map (`Journal.findEntry` bookLedger s) entries]


spec :: Spec
spec = describe "runDepreciation" $ do
    it
        "FR-AST-005 generates a draft depreciation entry from a system decision unless posting is requested"
        $ do
            a <- valued
            c <- expectCommitted (runDepreciation (envOn 6) (asState a) (march False))
            let
                later = committedState c
            statuses <- entryStatuses later (committedResponse c)
            statuses `shouldBe` [Journal.Draft]
            map depreciatedResource (responseDepreciations (committedResponse c))
                `shouldBe` [displayResourceIn (bookAssets later) (asResource a)]
    it "FR-AST-005 posts the entry only when the user asks for it" $ do
        a <- valued
        c <- expectCommitted (runDepreciation (envOn 6) (asState a) (march True))
        statuses <- entryStatuses (committedState c) (committedResponse c)
        statuses `shouldBe` [Journal.Posted]
    it "does not generate a second entry for a month already depreciated (nothing to record)" $ do
        a <- valued
        c <- expectCommitted (runDepreciation (envOn 6) (asState a) (march False))
        runDepreciation (envOn 7) (committedState c) (march False) `shouldSatisfy` \case Left NothingToRecord -> True; _ -> False
    it "rejects a date outside the requested period through the domain" $ do
        a <- valued
        runDepreciation (envOn 6) (asState a) (RunDepreciationRequest "2027-03" (read "2027-04-30") False)
            `shouldSatisfy` isRejected
