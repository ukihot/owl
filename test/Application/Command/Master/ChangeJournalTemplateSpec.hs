-- | 仕訳辞書の変更（FR-MST-005、MS3）。
module Application.Command.Master.ChangeJournalTemplateSpec (spec) where

import Test.Hspec

import Application.Command.Env (committedState)
import Application.Command.Master.ChangeJournalTemplate
import Application.Port.Master.ChangeJournalTemplate
import Application.Port.Resolve.Input (JournalTemplateRequest (..))
import Application.Port.Resolve.Reference (resolveJournalTemplate)
import Domain.Book (bookJournalTemplates)
import Domain.Master.JournalTemplate (findJournalTemplate, journalTemplateContent, jtName)
import Support.AppFixtures


spec :: Spec
spec = describe "changeJournalTemplate" $ do
    it "MS3 changes the content under the same reference" $ do
        (s, shown) <- withTemplate
        c <-
            expectCommitted
                ( changeJournalTemplate
                    (envOn 3)
                    s
                    (ChangeJournalTemplateRequest shown templateRequest {jtrName = "消耗品（改）"} "名称を直す")
                )
        i <- expectResolved (resolveJournalTemplate (bookJournalTemplates (committedState c)) shown)
        fmap
            (jtName . journalTemplateContent)
            (findJournalTemplate i (bookJournalTemplates (committedState c)))
            `shouldBe` Just "消耗品（改）"
    it "rejects an unchanged change and a blank reason" $ do
        (s, shown) <- withTemplate
        changeJournalTemplate (envOn 3) s (ChangeJournalTemplateRequest shown templateRequest "理由")
            `shouldSatisfy` isRejected
        requestErrors
            ( changeJournalTemplate
                (envOn 3)
                s
                (ChangeJournalTemplateRequest shown templateRequest {jtrName = "改"} " ")
            )
            `shouldSatisfy` (not . null)
    it "rejects an unknown template reference" $ do
        (s, _) <- withTemplate
        requestErrors
            ( changeJournalTemplate
                (envOn 3)
                s
                (ChangeJournalTemplateRequest "TPL-00000000" templateRequest {jtrName = "改"} "理由")
            )
            `shouldSatisfy` (not . null)
