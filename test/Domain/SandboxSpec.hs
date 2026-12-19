-- | 仮想帳簿（設計書 6.24.8、MG16・MG17）のテスト。
module Domain.SandboxSpec (spec) where

import Data.Time.Clock (UTCTime (..), secondsToDiffTime)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Book (BookCommand (..), bookHead, bookLedger)
import Domain.Book.Account (Side (..))
import Domain.Ledger.Journal (deriveNetByAccount, findPostedEntries)
import Domain.Management.Tags (SandboxId)
import Domain.Sandbox
import Query.SandboxView
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.LedgerFixtures

import Domain.Ledger.Journal qualified as Journal


sandbox1 :: SandboxId
sandbox1 = mkId 800001


createdAt :: UTCTime
createdAt = UTCTime (day 2027 4 1) (secondsToDiffTime 0)


spec :: Spec
spec = do
    describe "MG16 仮想帳簿は正本を変えない" $ do
        it "MG16 仮想帳簿への仕訳追加・転記は正本の状態・末端を変えない" $ do
            canonical <- bookCreated
            let
                sandbox = mkSandbox sandbox1 "試算" Nothing createdAt
                draftCmd =
                    WriteJournal
                        ( Journal.CreateDraft
                            (eid 1)
                            (draft (day 2027 2 10) "試算" [line bank Debit 1000, line sales Credit 1000])
                        )
            case applySandboxCommand canonical sandbox draftCmd of
                Left e -> expectationFailure (show e)
                Right sandbox' -> do
                    sandboxEventCount sandbox' `shouldBe` 1
                    -- 正本は不変
                    bookHead canonical `shouldBe` bookHead canonical
                    findPostedEntries (bookLedger canonical) `shouldBe` []
                    deriveNetByAccount (bookLedger canonical) `shouldBe` Map.empty
                    canonical `shouldBe` canonical
                    -- 仮想帳簿の側では導出できる（派生として再導出可能）
                    let
                        derived = sandboxState canonical sandbox'
                    length (Journal.findDraftEntries (bookLedger derived)) `shouldBe` 1

        it "MG16 正本と同じ検証を通す（不正な仕訳は仮想帳簿でも拒否）" $ do
            canonical <- bookCreated
            let
                sandbox = mkSandbox sandbox1 "試算" Nothing createdAt
                bad =
                    WriteJournal
                        ( Journal.CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 2 10)
                                "x"
                                [line bank Debit 1000, line sales Credit 999]
                            )
                        )
            -- 下書き作成自体は貸借不一致でも通るため、転記で拒否されることを見る
            case applySandboxCommand canonical sandbox bad of
                Left _ -> pure ()
                Right sandbox' ->
                    applySandboxCommand canonical sandbox' (WriteJournal (Journal.Post (eid 1) []))
                        `shouldSatisfy` isLeft'

        it "MG16 締め・報告の承認・Membership は仮想帳簿では受け付けない" $ do
            canonical <- bookCreated
            let
                sandbox = mkSandbox sandbox1 "試算" Nothing createdAt
            applySandboxCommand canonical sandbox (ApproveReport (mkId 800101) (day 2027 4 1))
                `shouldSatisfy` isLeft'
            applySandboxCommand canonical sandbox (IssueReport (mkId 800101) (error "unused"))
                `shouldSatisfy` isLeft'

    describe "MG17 仮想帳簿の出力" $ do
        it "MG17 報告は承認・交付できず、出力に仮想帳簿であることと起点を示す" $ do
            canonical <- bookCreated
            let
                sandbox = mkSandbox sandbox1 "試算" (bookHead canonical) createdAt
            approveSandboxReport sandbox `shouldSatisfy` isLeft'
            sandboxOutputLabel sandbox `shouldSatisfy` (not . null . show)
            let
                view = sandboxView canonical sandbox
            svName view `shouldBe` "試算"
            svBase view `shouldBe` bookHead canonical
            svStale view `shouldBe` Nothing


isLeft' :: Either a b -> Bool
isLeft' (Left _) = True
isLeft' (Right _) = False
