{- | スキャナ保存の評価（設計書 6.20.9, FR-SCN-001・002）。同梱の規則のデータを使う。

電子取引データの要件で代用せず、スキャナ保存の規則（重要書類・一般書類）で評価する。
解像度・階調の下限は規則のデータから読み、境界値（下限ちょうど・下限未満）で確かめる。
紙の原本の廃棄は、要件を満たした評価でも「勧める」ものにはしない（FR-SCN-002）。
-}
module Domain.Preservation.ScannerSpec (spec) where

import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime, nominalDay, secondsToDiffTime)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Evidence (DocumentKind (..), ScanColor (..), ScanInfo (..))
import Domain.LegalRule hiding (applyEvent, decide)
import Domain.Preservation
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Id (Id)
import Domain.Storage (Availability (..))
import Domain.Taxpayer (PeriodProfile (..))
import Support.Fixtures (mkId)
import Support.Rules
import Support.TaxpayerFixtures


evidence :: Id k
evidence = mkId 1


txDay :: Day
txDay = fromGregorian 2026 5 10


now :: UTCTime
now = UTCTime (fromGregorian 2026 6 1) (secondsToDiffTime 36000)


declaredYes :: RuleSet -> PracticeDeclaration
declaredYes set =
    PracticeDeclaration
        SearchFunction
        (Map.fromList [(c, True) | r <- ruleSetRules set, c <- preconditions r])


indexRecord :: PreservationRecord
indexRecord =
    PreservationRecord
        (mkId 22)
        evidence
        Nothing
        SearchIndexBuilt
        now
        (declaredUser "owner")
        "索引を作成"
        Nothing


goodScan :: ScanInfo
goodScan =
    ScanInfo {
        scanResolutionDpi = Just 300
        , scanGradationLevels = Just 256
        , scanColor = Just ColorScan
        , scanDocumentSize = Just "A4"
        , scanDevice = Just "複合機"
        }


scannerInput :: RuleSet -> PeriodProfile -> PreservationObligation -> ComplianceInput
scannerInput set profile obligation =
    ComplianceInput {
        ciClassification = Just ScannerPreservation
        , ciObligations = [obligation]
        , ciRecords = [indexRecord]
        , ciTaxProfile = Just profile
        , ciDeclaration = Just (declaredYes set)
        , ciLocations = [LocationFact (mkId 3) Verified now (Just now)]
        , ciTransactionDay = txDay
        , ciNow = now
        , ciFreshness = 30 * nominalDay
        , ciScan = Just goodScan
        , ciDocumentKind = Just Invoice
        }


resultOf :: Maybe RuleSet -> ComplianceInput -> ComplianceResult
resultOf set input = let (r, _, _) = assessCompliance set input in r


findingsOf :: Maybe RuleSet -> ComplianceInput -> [Finding]
findingsOf set input = let (_, _, fs) = assessCompliance set input in fs


spec :: Spec
spec = do
    set <- runIO bundledRules
    profile <- runIO (individualProfile 2026)
    obligation <-
        runIO
            ( pure
                ( establishObligation
                    (mkId 10)
                    evidence
                    (profilePeriod profile)
                    (ObligationInput OtherDocuments (Just txDay) (Just True) Nothing)
                    ( calculateWith
                        set
                        (profileRules profile)
                        ( retentionInputFor
                            profile
                            (profileRange profile)
                            (ObligationInput OtherDocuments (Just txDay) (Just True) Nothing)
                        )
                        Nothing
                    )
                )
            )
    let
        ok = scannerInput set profile obligation

    describe "FR-SCN-001 スキャナ保存の評価（重要書類）" $ do
        it "is compliant when scan facts, answers, search and the original all hold, with the scanner rules" $ do
            let
                (result, refs, _) = assessCompliance (Just set) ok
            important <- bundledRule "scanner.preservation.important" 1
            resolution <- bundledRule "scanner.minimum-resolution" 1
            result `shouldBe` Compliant
            refs `shouldContain` [ruleRef important]
            refs `shouldContain` [ruleRef resolution]
        it "does not substitute the electronic-transaction rules" $ do
            let
                (_, refs, _) = assessCompliance (Just set) ok
            etx <- bundledRule "etx.preservation" 1
            refs `shouldNotContain` [ruleRef etx]
        it "needs review without scan facts or with unknown resolution" $ do
            resultOf (Just set) ok {ciScan = Nothing} `shouldBe` NeedsReview
            resultOf (Just set) ok {ciScan = Just goodScan {scanResolutionDpi = Nothing}}
                `shouldBe` NeedsReview
            findingsOf (Just set) ok {ciScan = Nothing} `shouldSatisfy` any \case
                Undetermined ScannerResolutionRequirement ScanInfoMissing -> True
                _ -> False
        it "is not compliant below the resolution and gradation limits read from the rules (boundary)" $ do
            resolution <- bundledRule "scanner.minimum-resolution" 1
            gradation <- bundledRule "scanner.minimum-gradation" 1
            dpi <- case value resolution of
                MinimumCount n -> pure n
                other -> fail (show other)
            levels <- case value gradation of
                MinimumCount n -> pure n
                other -> fail (show other)
            resultOf (Just set) ok {ciScan = Just goodScan {scanResolutionDpi = Just dpi}}
                `shouldBe` Compliant
            resultOf (Just set) ok {ciScan = Just goodScan {scanResolutionDpi = Just (dpi - 1)}}
                `shouldNotBe` Compliant
            findingsOf (Just set) ok {ciScan = Just goodScan {scanResolutionDpi = Just (dpi - 1)}}
                `shouldSatisfy` any \case
                    Unsatisfied ScannerResolutionRequirement (ResolutionTooLow actual required) ->
                        actual == dpi - 1 && required == dpi
                    _ -> False
            resultOf (Just set) ok {ciScan = Just goodScan {scanGradationLevels = Just (levels - 1)}}
                `shouldNotBe` Compliant
        it "requires a colour scan for an important document" $ do
            resultOf (Just set) ok {ciScan = Just goodScan {scanColor = Just GrayscaleScan}}
                `shouldNotBe` Compliant
            findingsOf (Just set) ok {ciScan = Just goodScan {scanColor = Just GrayscaleScan}}
                `shouldSatisfy` any \case
                    Unsatisfied ScannerGradationRequirement ColorScanRequired -> True
                    _ -> False
            resultOf (Just set) ok {ciScan = Just goodScan {scanColor = Nothing}} `shouldBe` NeedsReview
        it "needs review when a scanner precondition is unanswered or denied" $ do
            resultOf
                (Just set)
                ok {ciDeclaration = Just (PracticeDeclaration SearchFunction Map.empty)}
                `shouldBe` NeedsReview
            let
                denied =
                    (declaredYes set) {
                        declaredAnswers =
                            Map.insert
                                (Condition "scanner.input-period")
                                False
                                (declaredAnswers (declaredYes set))
                        }
            resultOf (Just set) ok {ciDeclaration = Just denied} `shouldNotBe` Compliant
        it "needs review without an adopted rule set and before the scanner rule applies" $ do
            resultOf Nothing ok `shouldBe` NeedsReview
            important <- bundledRule "scanner.preservation.important" 1
            resultOf (Just set) ok {ciTransactionDay = dayBefore (firstDay important)}
                `shouldBe` NeedsReview
        it "is not compliant without a search index or with a missing original" $ do
            resultOf (Just set) ok {ciRecords = []} `shouldNotBe` Compliant
            resultOf (Just set) ok {ciLocations = [LocationFact (mkId 3) Missing now Nothing]}
                `shouldBe` NonCompliant
            resultOf
                (Just set)
                ok {ciLocations = [LocationFact (mkId 3) Verified now (Just (addUTCTime (-(60 * nominalDay)) now))]}
                `shouldBe` NeedsReview

    describe "FR-SCN-001 一般書類と書類の区分" $ do
        it "accepts a grayscale scan for a general document under the general rule" $ do
            let
                general =
                    ok {
                        ciDocumentKind = Just PurchaseOrder
                        , ciScan = Just goodScan {scanColor = Just GrayscaleScan}
                        }
                (result, refs, _) = assessCompliance (Just set) general
            rule <- bundledRule "scanner.preservation.general" 1
            result `shouldBe` Compliant
            refs `shouldContain` [ruleRef rule]
        it "needs review when the document class cannot be determined" $ do
            resultOf (Just set) ok {ciDocumentKind = Just (OtherBusinessDocument "メモ")}
                `shouldBe` NeedsReview
            resultOf (Just set) ok {ciDocumentKind = Nothing} `shouldBe` NeedsReview
            findingsOf (Just set) ok {ciDocumentKind = Nothing} `shouldSatisfy` any \case
                Undetermined ScannerClassRequirement DocumentClassUnknown -> True
                _ -> False
        it "classifies the known document kinds" $ do
            scannerDocumentClass Invoice `shouldBe` Just ImportantDocument
            scannerDocumentClass Receipt `shouldBe` Just ImportantDocument
            scannerDocumentClass Contract `shouldBe` Just ImportantDocument
            scannerDocumentClass PurchaseOrder `shouldBe` Just GeneralDocument
            scannerDocumentClass (OtherBusinessDocument "x") `shouldBe` Nothing

    describe "FR-SCN-002 紙の原本の廃棄" $ do
        it "never recommends disposal; it only reports whether the requirements were met" $ do
            assessPaperDisposal Compliant `shouldBe` PaperDisposalRequirementsMet
            assessPaperDisposal PartiallyCompliant `shouldBe` PaperDisposalRequirementsUnmet
            assessPaperDisposal NonCompliant `shouldBe` PaperDisposalRequirementsUnmet
            assessPaperDisposal NeedsReview `shouldBe` PaperDisposalNeedsReview
            assessPaperDisposal NotEvaluated `shouldBe` PaperDisposalNeedsReview
            assessPaperDisposal NotApplicable `shouldBe` PaperDisposalNotAssessed
