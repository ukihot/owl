-- | プレゼンター：単純な取引の一括記録の応答（要件 7.1, UX-006）。
module Owl.Interface.Presenter.Transaction.RecordTransactionSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Transaction.RecordTransaction (RecordTransactionResponse (..))
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Presenter.Notice (Notice (..), Tone (..))
import Owl.Interface.Presenter.Transaction.RecordTransaction
import Support.AppFixtures (mentions)


spec :: Spec
spec = describe "presentRecorded" $ do
    it "UX-006 names the fact, decision and entry recorded separately by short ids" $ do
        let
            notice = presentRecorded English (RecordTransactionResponse "EVT-1" "DEC-2" "JE-3" True)
        noticeTone notice `shouldBe` Succeeded
        all (`mentions` notice) ["EVT-1", "DEC-2", "JE-3", "posted"] `shouldBe` True
    it "says a journal entry left unposted is a draft" $
        presentRecorded English (RecordTransactionResponse "EVT-1" "DEC-2" "JE-3" False)
            `shouldSatisfy` mentions "draft"
