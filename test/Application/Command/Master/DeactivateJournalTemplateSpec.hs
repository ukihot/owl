-- | 仕訳辞書の使用停止と再開（FR-MST-005、MS4）。
module Application.Command.Master.DeactivateJournalTemplateSpec (spec) where

import Test.Hspec

import Application.Command.Env (committedState)
import Application.Command.Master.DeactivateJournalTemplate
import Application.Command.Master.ReactivateJournalTemplate
import Application.Port.Master.DeactivateJournalTemplate
import Application.Port.Master.ReactivateJournalTemplate
import Application.Port.Resolve.Reference (resolveJournalTemplate)
import Domain.Book (bookJournalTemplates)
import Domain.Master.JournalTemplate (findJournalTemplate, isActive)
import Support.AppFixtures


spec :: Spec
spec = describe "deactivateJournalTemplate / reactivateJournalTemplate" $ do
    it "MS4 stops and resumes use without deleting the template" $ do
        (s, shown) <- withTemplate
        stopped <-
            expectCommitted
                (deactivateJournalTemplate (envOn 3) s (DeactivateJournalTemplateRequest shown "使わない"))
        i <- expectResolved (resolveJournalTemplate (bookJournalTemplates (committedState stopped)) shown)
        fmap isActive (findJournalTemplate i (bookJournalTemplates (committedState stopped)))
            `shouldBe` Just False
        resumed <-
            expectCommitted
                ( reactivateJournalTemplate
                    (envOn 4)
                    (committedState stopped)
                    (ReactivateJournalTemplateRequest shown "また使う")
                )
        fmap isActive (findJournalTemplate i (bookJournalTemplates (committedState resumed)))
            `shouldBe` Just True
    it "rejects stopping twice and resuming an active template" $ do
        (s, shown) <- withTemplate
        reactivateJournalTemplate (envOn 3) s (ReactivateJournalTemplateRequest shown "理由")
            `shouldSatisfy` isRejected
        stopped <-
            expectCommitted
                (deactivateJournalTemplate (envOn 3) s (DeactivateJournalTemplateRequest shown "使わない"))
        deactivateJournalTemplate
            (envOn 4)
            (committedState stopped)
            (DeactivateJournalTemplateRequest shown "理由")
            `shouldSatisfy` isRejected
