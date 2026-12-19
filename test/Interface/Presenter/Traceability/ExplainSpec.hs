{- | 説明系の表示（設計書 11.4、要件定義 17.4〜17.7）。

状態は語で示し、既出ノード・省略・不足を明示すること、文言が言語で切り替わることを確かめる。
-}
module Interface.Presenter.Traceability.ExplainSpec (spec) where

import Data.Foldable (toList)
import Data.List (find)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Shared.Ref (EntityRef (..))
import Interface.Catalog.Language (Language (..))
import Interface.Catalog.Traceability.Explain (graphHeadingText, traceHeadingText)
import Interface.Presenter.Traceability.Explain
import Query.Explanation (balanceContributions, explainBalance)
import Query.Traceability
import Support.History (History (..), richHistory)


spec :: Spec
spec = describe "Interface.Presenter.Traceability.Explain" $ do
    it "FR-GRP-003 renders the graph tree with relations in Japanese and English" do
        history <- richHistory
        let
            Right projection = projectTrace [(header, toList events) | (header, events) <- historyTxs history]
            Just root =
                find
                    ((== JournalNode) . summaryKind . snd)
                    (Map.toList (projectionNodes projection))
            Right tree = explore (defaultGraphQuery (fst root)) projection
            ja = presentTraceTree Japanese (historyState history) (traceHeadingText Japanese) tree
            en = presentTraceTree English (historyState history) (graphHeadingText English) tree
        T.unlines ja `shouldSatisfy` T.isInfixOf "由来と訂正の連鎖"
        T.unlines ja `shouldSatisfy` T.isInfixOf "由来"
        T.unlines en `shouldSatisfy` T.isInfixOf "Accounting graph"
        T.unlines en `shouldSatisfy` T.isInfixOf "derived from"
    it "FR-TRC-020 AC-030 renders a balance with contributions and missing grounds" do
        history <- richHistory
        let
            Right projection = projectTrace [(header, toList events) | (header, events) <- historyTxs history]
            accounts =
                [ accountId
                | (EntityNode (RefAccount accountId), summary) <-
                    Map.toList (projectionNodes projection)
                , summaryKind summary == AccountNode
                ]
            Just explanation =
                find
                    (not . null . balanceContributions)
                    [e | accountId <- accounts, Right e <- [explainBalance projection accountId Nothing]]
        let
            shown = presentBalanceExplanation Japanese (historyState history) explanation
        T.unlines shown `shouldSatisfy` T.isInfixOf "残高"
        T.unlines shown `shouldSatisfy` T.isInfixOf "不足している根拠"
