{- | 法令の規則（設計書 6.19, FR-RUL-001〜005）。

ここで使う規則は検証のための架空のデータであり、実在の法令の値ではない。
-}
module Owl.Domain.LegalRuleSpec (spec) where

import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (addDays)
import Test.Hspec
import Test.QuickCheck (checkCoverage, choose, cover, elements, forAll, frequency, (===))

import Data.Text qualified as T

import Owl.Domain.Evidence (AcquisitionMethod (..), DocumentKind (..))
import Owl.Domain.LegalRule
import Support.Fixtures (day, yen)


rid :: Text -> RuleId
rid t = fromMaybe (error ("fixture rule id: " <> T.unpack t)) (mkRuleId t)


ver :: Int -> RuleVersion
ver n = fromMaybe (error ("fixture version: " <> show n)) (mkRuleVersion n)


setVer :: RuleSetVersion
setVer = fromMaybe (error "fixture set version") (mkRuleSetVersion "test-2027.1")


checkedSource :: Source
checkedSource =
    Source
        { authority = "国税庁"
        , title = "検証用の資料"
        , url = "https://www.nta.go.jp/example"
        , publishedOn = day 2025 4 1
        , provision = "第1条"
        , verifiedOn = Just (day 2026 12 1)
        }


-- | 2026-10-01 から適用される、一次資料で確認済みの規則（版 1）。
rule :: LegalRule
rule =
    LegalRule
        { ruleId = rid "test.rate"
        , ruleVersion = ver 1
        , appliesTo = anyone
        , effective = EffectivePeriod (day 2026 4 1) (day 2026 10 1) Nothing
        , preconditions = [Condition "検証用の前提"]
        , value = Percentage 0.2
        , exceptions = []
        , evaluator = EvaluatorVersion 1
        , source = checkedSource
        , review = PrimarySourceChecked
        }


-- | 版 1 が 2027-09-30 で終わり、版 2 が 2027-10-01 から始まる組。
amended :: [LegalRule]
amended =
    [ firstVersion
    , rule
        { ruleVersion = ver 2
        , effective = EffectivePeriod (day 2027 4 1) (day 2027 10 1) Nothing
        , value = Percentage 0.3
        }
    ]


firstVersion :: LegalRule
firstVersion = rule {effective = EffectivePeriod (day 2026 4 1) (day 2026 10 1) (Just (day 2027 9 30))}


setOf :: [LegalRule] -> RuleSet
setOf rs = either (error . ("fixture rule set: " <>) . show) id (mkRuleSet setVer rs)


nobody :: Subject
nobody = Subject Nothing Nothing Nothing


individual :: Subject
individual = nobody {subjectTaxpayer = Just IndividualBusiness}


selectedVersion :: RuleSet -> Subject -> Integer -> Int -> Int -> Either RuleGap Int
selectedVersion set subject y m d = ruleVersionNumber . ruleVersion <$> selectRule set (rid "test.rate") subject (day y m d)


spec :: Spec
spec = do
    describe "RuleId・RuleVersion" $ do
        it "accepts lower-case dotted identifiers" $
            ruleIdText <$> mkRuleId "retention.individual.consumption-tax-documents"
                `shouldBe` Just "retention.individual.consumption-tax-documents"
        it "rejects empty, spaced, upper-case and path-like identifiers" $
            map mkRuleId ["", " ", "Test.Rate", "test rate", "../rules", "test/rate", ".rate", "rate."]
                `shouldSatisfy` all isNothing
        it "starts versions at 1" $ do
            map (fmap ruleVersionNumber . mkRuleVersion) [0, -1, 1, 2]
                `shouldBe` [Nothing, Nothing, Just 1, Just 2]
        it "rejects a blank rule set version" $
            map (isJust . mkRuleSetVersion) ["", "  ", "jp-2027.1"] `shouldBe` [False, False, True]

    describe "FR-RUL-003 確認状態" $ do
        it "only a professional review counts as professionally reviewed" $
            map
                isProfessionallyReviewed
                [Draft, PrimarySourceChecked, ProfessionalReviewed "税理士 山田" (day 2027 1 5)]
                `shouldBe` [False, False, True]
        it "the reference carries the review status for every judgement" $
            ruleRef rule `shouldBe` LegalRuleRef (rid "test.rate") (ver 1) PrimarySourceChecked

    describe "FR-RUL-001 FR-RUL-002 規則の検査" $ do
        it "accepts a rule checked against a primary source" $ validateRule rule `shouldBe` []
        it "accepts the primary-source sites of the NTA, e-Gov and the Ministry of Finance" $
            mapM_
                (\u -> validateRule rule {source = checkedSource {url = u}} `shouldBe` [])
                [ "https://www.nta.go.jp/law/tsutatsu/example.htm"
                , "https://elaws.e-gov.go.jp/document?lawid=example"
                , "https://laws.e-gov.go.jp/law/example"
                , "https://www.mof.go.jp/tax_policy/example.html"
                ]
        it "FR-RUL-002 rejects a commentary article as the source of a checked rule" $
            mapM_
                ( \u ->
                    validateRule rule {source = checkedSource {url = u}}
                        `shouldBe` [NotPrimarySource (rid "test.rate") (ver 1) u]
                )
                [ "https://tax-blog.example.com/two-tenths"
                , "http://www.nta.go.jp/example"
                , "https://www.nta.go.jp.evil.example/example"
                , "https://evilnta.go.jp/example"
                , "https://user@www.nta.go.jp@evil.example/"
                ]
        it "keeps a draft from any site (it is never used to judge)" $
            validateRule
                rule
                    { review = Draft
                    , source = checkedSource {url = "https://tax-blog.example.com/", verifiedOn = Nothing}
                    }
                `shouldBe` []
        it "requires the date the primary source was checked" $
            validateRule rule {source = checkedSource {verifiedOn = Nothing}}
                `shouldBe` [MissingVerification (rid "test.rate") (ver 1)]
        it "FR-RUL-003 rejects a professional review without the reviewer's name" $
            validateRule rule {review = ProfessionalReviewed " " (day 2027 1 5)}
                `shouldBe` [MissingReviewer (rid "test.rate") (ver 1)]
        it "requires the authority, title, URL and provision" $
            validateRule
                rule
                    { review = Draft
                    , source = checkedSource {authority = "", title = " ", url = "", provision = ""}
                    }
                `shouldBe` map (EmptySourceField (rid "test.rate") (ver 1)) ["authority", "title", "url", "provision"]
        it "rejects an applicable period that ends before it starts" $
            validateRule
                rule {effective = EffectivePeriod (day 2026 4 1) (day 2026 10 1) (Just (day 2026 9 30))}
                `shouldBe` [InvalidEffectivePeriod (rid "test.rate") (ver 1)]
        it "accepts a period of a single day" $
            validateRule
                rule {effective = EffectivePeriod (day 2026 4 1) (day 2026 10 1) (Just (day 2026 10 1))}
                `shouldBe` []
        it "rejects a percentage outside 0..1 and a negative amount" $
            map
                (\v -> validateRule rule {value = v})
                [ Percentage (-0.1)
                , Percentage 1.01
                , Percentage 0
                , Percentage 1
                , Threshold (yen (-1))
                , AmountCap (yen 0)
                ]
                `shouldBe` [ [InvalidRuleValue (rid "test.rate") (ver 1)]
                           , [InvalidRuleValue (rid "test.rate") (ver 1)]
                           , []
                           , []
                           , [InvalidRuleValue (rid "test.rate") (ver 1)]
                           , []
                           ]
        it "reports every problem at once" $
            length
                ( validateRule
                    rule
                        { review = ProfessionalReviewed "" (day 2027 1 5)
                        , source = checkedSource {verifiedOn = Nothing, title = ""}
                        , value = Percentage 2
                        }
                )
                `shouldBe` 4

    describe "FR-RUL-004 規則の組" $ do
        it "rejects two rules with the same identifier and version" $
            mkRuleSet setVer [rule, rule {value = Percentage 0.25}]
                `shouldBe` Left [DuplicateRuleVersion (rid "test.rate") (ver 1)]
        it "rejects a set containing an invalid rule" $
            mkRuleSet setVer [rule {source = checkedSource {verifiedOn = Nothing}}]
                `shouldBe` Left [MissingVerification (rid "test.rate") (ver 1)]
        it "keeps the rules and version of a valid set" $
            fmap (\s -> (ruleSetVersion s, ruleSetRules s)) (mkRuleSet setVer amended)
                `shouldBe` Right (setVer, amended)

    describe "FR-RUL-005 6.19.2 規則の選択" $ do
        it "a rule is effective from its first day through its last day" $
            map
                (\d -> isEffectiveOn d firstVersion)
                [day 2026 9 30, day 2026 10 1, day 2027 9 30, day 2027 10 1]
                `shouldBe` [False, True, True, False]
        it "switches versions between the day before and the first day of an amendment" $ do
            selectedVersion (setOf amended) individual 2027 9 30 `shouldBe` Right 1
            selectedVersion (setOf amended) individual 2027 10 1 `shouldBe` Right 2
        it "finds no rule before the first version applies" $
            selectedVersion (setOf amended) individual 2026 9 30
                `shouldBe` Left (NoRuleFor (rid "test.rate") (day 2026 9 30))
        it "finds no rule for another identifier" $
            ruleId <$> selectRule (setOf amended) (rid "test.other") individual (day 2027 1 1)
                `shouldBe` Left (NoRuleFor (rid "test.other") (day 2027 1 1))
        it "FR-RUL-003 a draft alone is a gap, not a rule" $
            selectRule (setOf [rule {review = Draft}]) (rid "test.rate") individual (day 2027 1 1)
                `shouldBe` Left (DraftOnly (LegalRuleRef (rid "test.rate") (ver 1) Draft))
        it "prefers a checked version over an overlapping draft" $
            selectedVersion (setOf [rule, rule {ruleVersion = ver 2, review = Draft}]) individual 2027 1 1
                `shouldBe` Right 1
        it "refuses to choose between overlapping checked versions" $
            selectRule (setOf [rule, rule {ruleVersion = ver 2}]) (rid "test.rate") individual (day 2027 1 1)
                `shouldBe` Left (AmbiguousRules (rid "test.rate") [ver 1, ver 2])
        it "applies a restricted rule only to its subjects" $ do
            let
                set =
                    setOf
                        [ rule
                            { appliesTo =
                                anyone {forTaxpayers = [IndividualBusiness], forAcquisitions = [EmailAttachment, WebDownload]}
                            }
                        ]
                subject = individual {subjectAcquisition = Just WebDownload}
            selectedVersion set subject 2027 1 1 `shouldBe` Right 1
            selectedVersion set subject {subjectTaxpayer = Just Corporation} 2027 1 1 `shouldSatisfy` isGap
            selectedVersion set subject {subjectAcquisition = Just PaperOriginal} 2027 1 1 `shouldSatisfy` isGap
        it "does not apply a restricted rule to a subject whose attribute is unknown" $ do
            let
                set = setOf [rule {appliesTo = anyone {forDocuments = [Invoice]}}]
            selectedVersion set nobody {subjectDocument = Just Invoice} 2027 1 1 `shouldBe` Right 1
            selectedVersion set nobody 2027 1 1 `shouldSatisfy` isGap
        it "applies an unrestricted rule to anyone" $
            selectedVersion (setOf [rule]) nobody 2027 1 1 `shouldBe` Right 1
        it "FR-RUL-004 adding a later version does not change the rule chosen for an earlier day"
            $ checkCoverage
            $ forAll
                ((,) <$> choose (0, 760) <*> frequency [(1, elements [Draft]), (3, elements [PrimarySourceChecked])])
            $ \(offset, status) ->
                let
                    d = addDays offset (day 2026 9 1)
                    later =
                        rule
                            { ruleVersion = ver 3
                            , effective = EffectivePeriod (day 2028 4 1) (day 2028 10 1) Nothing
                            , review = status
                            }
                    old = selectRule (setOf amended) (rid "test.rate") individual d
                    new = selectRule (setOf (amended <> [later])) (rid "test.rate") individual d
                in
                    cover 3 (isGap old) "no rule yet" $
                        cover 30 (fmap (ruleVersionNumber . ruleVersion) old == Right 1) "version 1" $
                            cover 30 (fmap (ruleVersionNumber . ruleVersion) old == Right 2) "version 2" $
                                new === old

    describe "6.19.1 FR-RUL-004 FR-RUL-005 規則の組の採用（正本に写しを記録する）" $ do
        let
            adopted = adoptAll [setOf [rule]]
            otherVersion =
                either (error . show) id (mkRuleSet (setVersion "test-2027.2") [rule, rule {ruleVersion = ver 2}])
        it "records the adopted set so that past judgements can be reproduced with it" $
            findRuleSet setVer adopted `shouldBe` Just (setOf [rule])
        it "finds an adopted rule by identifier and version" $ do
            findAdoptedRule (rid "test.rate") (ver 1) adopted `shouldBe` Just rule
            findAdoptedRule (rid "test.rate") (ver 2) adopted `shouldBe` Nothing
        it "rejects adopting the same set version twice" $
            decide (AdoptRuleSet (setOf [rule])) adopted `shouldBe` Left [RuleSetAlreadyAdopted setVer]
        it "FR-RUL-004 rejects a later set that changes an adopted rule version" $
            decide
                ( AdoptRuleSet
                    (either (error . show) id (mkRuleSet (setVersion "test-2027.2") [rule {value = Percentage 0.25}]))
                )
                adopted
                `shouldBe` Left [RuleVersionChanged (rid "test.rate") (ver 1)]
        it "accepts a later set that repeats an adopted version unchanged and adds a new one" $ do
            let
                both = adoptAll [setOf [rule], otherVersion]
            (findAdoptedRule (rid "test.rate") (ver 2) both, length (adoptedRuleSets both))
                `shouldBe` (Just rule {ruleVersion = ver 2}, 2)
        it "keeps the earlier set unchanged after a later set is adopted" $
            findRuleSet setVer (adoptAll [setOf [rule], otherVersion]) `shouldBe` Just (setOf [rule])
    where
        isGap :: Either a b -> Bool
        isGap = either (const True) (const False)
        setVersion t = fromMaybe (error "fixture set version") (mkRuleSetVersion t)
        adoptAll =
            foldl'
                (\st set -> either (error . show) (foldl' applyEvent st) (decide (AdoptRuleSet set) st))
                emptyLegalRuleState
