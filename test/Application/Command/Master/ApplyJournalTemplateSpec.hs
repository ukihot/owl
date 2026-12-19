-- | 仕訳辞書の展開（FR-MST-005、MS8）：下書きを作るだけで確定しない。
module Application.Command.Master.ApplyJournalTemplateSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Foldable qualified as Foldable

import Application.Command.Env (committedEvents, committedState)
import Application.Command.Master.ApplyJournalTemplate
import Application.Command.Master.ChangeJournalTemplate (changeJournalTemplate)
import Application.Command.Master.DeactivateJournalTemplate (deactivateJournalTemplate)
import Application.Port.Master.ApplyJournalTemplate
import Application.Port.Master.ChangeJournalTemplate
import Application.Port.Master.DeactivateJournalTemplate
import Application.Port.Resolve.Input (JournalTemplateRequest (..))
import Domain.Book (bookJournalTemplates, bookLedger)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal
    ( EntryStatus (..)
    , description
    , entryStatus
    , findDraftEntries
    , findPostedEntries
    , journalLines
    , lineAmount
    )
import Domain.Master.JournalTemplate
    ( findAllJournalTemplates
    , journalTemplateContent
    , jtDescription
    )
import Domain.Shared.Money (minor, toMoney)
import Support.AppFixtures


applyRequest :: Text -> ApplyJournalTemplateRequest
applyRequest shown =
    ApplyJournalTemplateRequest
        shown
        (fromGregorian 2027 4 5)
        Nothing
        [(1, 3000), (2, 3000)]
        "辞書から手入力"


spec :: Spec
spec = describe "applyJournalTemplate" $ do
    it "MS8 creates an editable draft and posts nothing" $ do
        (s, shown) <- withTemplate
        c <- expectCommitted (applyJournalTemplate (envOn 3) s (applyRequest shown))
        let
            ledger = bookLedger (committedState c)
        map entryStatus (findDraftEntries ledger) `shouldBe` [Draft]
        findPostedEntries ledger `shouldBe` []
        Foldable.toList (committedEvents c)
            `shouldSatisfy` all (\case JournalEvent _ -> True; _ -> False)
        case findDraftEntries ledger of
            [draft] -> do
                description draft `shouldBe` "消耗品の購入"
                map (minor . toMoney . lineAmount) (journalLines draft) `shouldBe` [3000, 3000]
            other -> expectationFailure ("expected one draft, got " <> show (length other))
    it "MS8 changing the template afterwards does not change the created draft" $ do
        (s, shown) <- withTemplate
        c <- expectCommitted (applyJournalTemplate (envOn 3) s (applyRequest shown))
        changed <-
            expectCommitted
                ( changeJournalTemplate
                    (envOn 4)
                    (committedState c)
                    ( ChangeJournalTemplateRequest
                        shown
                        templateRequest {jtrDescription = "別の摘要"}
                        "摘要を直す"
                    )
                )
        map description (findDraftEntries (bookLedger (committedState changed)))
            `shouldBe` ["消耗品の購入"]
        map
            (jtDescription . journalTemplateContent)
            (findAllJournalTemplates (bookJournalTemplates (committedState changed)))
            `shouldBe` ["別の摘要"]
    it "rejects expansion without the empty amounts, and of a stopped template" $ do
        (s, shown) <- withTemplate
        applyJournalTemplate
            (envOn 3)
            s
            (applyRequest shown) {ajtAmounts = [(1, 3000)]}
            `shouldSatisfy` isRejected
        stopped <-
            expectCommitted
                (deactivateJournalTemplate (envOn 3) s (DeactivateJournalTemplateRequest shown "使わない"))
        applyJournalTemplate (envOn 4) (committedState stopped) (applyRequest shown)
            `shouldSatisfy` isRejected
    it "rejects a non-positive amount before reaching the domain" $ do
        (s, shown) <- withTemplate
        requestErrors
            (applyJournalTemplate (envOn 3) s (applyRequest shown) {ajtAmounts = [(1, 0), (2, 0)]})
            `shouldSatisfy` (not . null)
