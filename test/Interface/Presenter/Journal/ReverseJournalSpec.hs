-- | プレゼンター：仕訳の取消の応答（FR-COR-001, J10）。
module Interface.Presenter.Journal.ReverseJournalSpec (spec) where

import Test.Hspec

import Application.Port.Journal.ReverseJournal (ReverseJournalResponse (..))
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Journal.ReverseJournal
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Support.AppFixtures (mentions)


spec :: Spec
spec = describe "presentReversed" $
    it "J10 names the reversal and every clearing cancelled with it" $ do
        let
            notice = presentReversed English (ReverseJournalResponse "JE-9" ["CLR-1", "CLR-2"])
        noticeTone notice `shouldBe` Succeeded
        all (`mentions` notice) ["JE-9", "CLR-1", "CLR-2"] `shouldBe` True
