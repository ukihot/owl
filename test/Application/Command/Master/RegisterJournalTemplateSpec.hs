-- | 仕訳辞書の登録（FR-MST-005）。
module Application.Command.Master.RegisterJournalTemplateSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Text qualified as T

import Application.Command.Master.RegisterJournalTemplate
import Application.Port.Master.RegisterJournalTemplate
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Input (JournalTemplateRequest (..), TemplateLineRequest (..))
import Application.Port.Resolve.Reference (resolveJournalTemplate)
import Domain.Book (bookJournalTemplates)
import Domain.Book.Account (Side (..))
import Domain.Master.JournalTemplate (findJournalTemplate, isActive, journalTemplateContent, jtName)
import Support.AppFixtures


spec :: Spec
spec = describe "registerJournalTemplate" $ do
    it "FR-MST-005 registers an active template and returns its TPL reference" $ do
        (s, shown) <- withTemplate
        shown `shouldSatisfy` T.isPrefixOf "TPL-"
        i <- expectResolved (resolveJournalTemplate (bookJournalTemplates s) shown)
        let
            found = findJournalTemplate i (bookJournalTemplates s)
        fmap isActive found `shouldBe` Just True
        fmap (jtName . journalTemplateContent) found `shouldBe` Just "消耗品の購入"
    it "rejects an unknown account code before reaching the domain" $ do
        s <- bookCreated
        let
            bad =
                templateRequest {
                    jtrLines =
                        TemplateLineRequest "9999" Nothing Nothing Debit Nothing
                            :| [TemplateLineRequest "1012" Nothing Nothing Credit Nothing]
                    }
        requestErrors (registerJournalTemplate (envOn 2) s (RegisterJournalTemplateRequest bad))
            `shouldBe` [UnknownAccountCode "9999"]
    it "rejects a non-positive fixed amount before reaching the domain" $ do
        s <- bookCreated
        let
            bad =
                templateRequest {
                    jtrLines =
                        TemplateLineRequest "5110" Nothing Nothing Debit (Just 0)
                            :| [TemplateLineRequest "1012" Nothing Nothing Credit (Just 0)]
                    }
        requestErrors (registerJournalTemplate (envOn 2) s (RegisterJournalTemplateRequest bad))
            `shouldBe` [NonPositiveAmount 0, NonPositiveAmount 0]
    it "rejects a summary account through the domain" $ do
        s <- bookCreated
        let
            bad =
                templateRequest {
                    jtrLines =
                        TemplateLineRequest "51" Nothing Nothing Debit Nothing
                            :| [TemplateLineRequest "1012" Nothing Nothing Credit Nothing]
                    }
        registerJournalTemplate (envOn 2) s (RegisterJournalTemplateRequest bad)
            `shouldSatisfy` isRejected
    it "rejects a blank name through the domain" $ do
        s <- bookCreated
        registerJournalTemplate
            (envOn 2)
            s
            (RegisterJournalTemplateRequest templateRequest {jtrName = " "})
            `shouldSatisfy` isRejected
