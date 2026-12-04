-- | 固定資産の売却・除却（FR-AST-007）。
module Owl.Application.Command.Asset.DisposeAssetSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Owl.Application.Command.Asset.DisposeAsset
import Owl.Application.Command.Asset.RunDepreciation (runDepreciation)
import Owl.Application.Command.Env
import Owl.Application.Command.Fact.RecordFact (recordFact)
import Owl.Application.Port.Asset.DisposeAsset
import Owl.Application.Port.Asset.RunDepreciation (RunDepreciationRequest (..))
import Owl.Application.Port.Fact.RecordFact (RecordFactRequest (..), RecordFactResponse (..))
import Owl.Application.Port.Resolve.Error (RequestError (..))
import Owl.Application.Port.Resolve.Input (FactContentRequest (..))
import Owl.Application.Port.Resolve.Reference
import Owl.Domain.Book
import Owl.Domain.Fact (FactDates (..), FactKind (..), InitialFactStatus (..))
import Support.AppFixtures

import Owl.Domain.Asset qualified as Asset
import Owl.Domain.Ledger.Journal qualified as Journal


-- | 2 月分の償却を確定したうえで、機材を 2027-02-28 に 90,000 円で売却した事実を記録した帳簿と、その事実の参照。
sold :: IO (AssetScenario, BookState, Text)
sold = do
    a <- valued
    d <-
        expectCommitted
            (runDepreciation (envOn 6) (asState a) (RunDepreciationRequest "2027-02" (read "2027-02-28") True))
    let
        content =
            purchaseContent
                { fcKind = ResourceDisposal
                , fcDates = FactDates (read "2027-02-28") Nothing Nothing Nothing Nothing
                , fcAmount = 90000
                }
    c <-
        expectCommitted
            ( recordFact
                (envOn 7)
                (committedState d)
                (RecordFactRequest Nothing content AsConfirmed "売買契約書に基づき手入力")
            )
    pure (a, committedState c, responseRecordedFact (committedResponse c))


disposal :: BookState -> AssetScenario -> Text -> DisposeAssetRequest
disposal s a fact =
    DisposeAssetRequest
        { dsResource = displayResourceIn (bookAssets s) (asResource a)
        , dsFact = fact
        , dsDate = read "2027-02-28"
        , dsProceeds = 90000
        , dsCashAccount = "1012"
        , dsGainAccount = "4001"
        , dsLossAccount = "5199"
        , dsReason = "買替えのため売却"
        , dsPost = False
        }


spec :: Spec
spec = describe "disposeAsset" $ do
    it "FR-AST-007 records the disposal with its decision and entry" $ do
        (a, s, fact) <- sold
        c <- expectCommitted (disposeAsset (envOn 8) s (disposal s a fact))
        let
            later = committedState c
        (Asset.valuationDisposal =<< Asset.findValuation (asResource a) (bookAssets later))
            `shouldSatisfy` (/= Nothing)
        entry <-
            expectResolved (resolveEntry (bookLedger later) (responseDisposalEntry (committedResponse c)))
        (Journal.entryStatus <$> Journal.findEntry entry (bookLedger later)) `shouldBe` Just Journal.Draft
        _ <-
            expectResolved
                (resolveDecision (bookDecisions later) (responseDisposalDecision (committedResponse c)))
        pure ()
    it "FR-AST-007 rejects a disposal before the depreciation of the month is posted through the domain" $ do
        a <- valued
        let
            content =
                purchaseContent
                    { fcKind = ResourceDisposal
                    , fcDates = FactDates (read "2027-02-28") Nothing Nothing Nothing Nothing
                    , fcAmount = 90000
                    }
        c <-
            expectCommitted
                (recordFact (envOn 6) (asState a) (RecordFactRequest Nothing content AsConfirmed "売買契約書"))
        let
            s = committedState c
        disposeAsset (envOn 7) s (disposal s a (responseRecordedFact (committedResponse c)))
            `shouldSatisfy` isRejected
    it "rejects a fact that is not a disposal through the domain" $ do
        (a, s, _) <- sold
        disposeAsset (envOn 8) s (disposal s a (displayFactIn (bookFacts s) (asPurchaseFact a)))
            `shouldSatisfy` isRejected
    it "reports an unknown resource and an empty reason at once" $ do
        (a, s, fact) <- sold
        requestErrors
            (disposeAsset (envOn 8) s (disposal s a fact) {dsResource = "AST-00000000", dsReason = ""})
            `shouldBe` [UnknownReference "AST-00000000", EmptyReason "reason"]
