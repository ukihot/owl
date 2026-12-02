-- | 証憑（設計書 6.3, FR-EVD-*）。
module Owl.Domain.EvidenceSpec (spec) where

import Test.Hspec
import Test.QuickCheck (checkCoverage, cover, elements, forAll, frequency, vectorOf)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Owl.Domain.Evidence
import Owl.Domain.Shared.Id (LineId (..))
import Owl.Domain.Shared.Ref
import Support.Fixtures

import Owl.Domain.Shared.Check qualified as Check


evd :: Int -> EvidenceId
evd n = mkId (400000 + n)


lnk :: Int -> LinkId
lnk n = mkId (410000 + n)


fact :: Int -> EntityRef
fact n = RefFact (mkId (420000 + n))


hashOf :: Char -> ContentHash
hashOf c = either (error . show) id (mkContentHash (T.replicate 64 (T.singleton c)))


input :: Char -> EvidenceInput
input c =
    EvidenceInput
        { eiHash = hashOf c
        , eiSize = 1024
        , eiMediaType = "application/pdf"
        , eiOriginalName = "invoice.pdf"
        , eiKind = Invoice
        , eiIssuedOn = Just (day 2027 1 10)
        , eiIssuer = Just "機材商事"
        , eiNote = Nothing
        }


-- | 存在する対象は fact 1〜9 のみ。
ctx :: EvidenceContext
ctx = EvidenceContext {subjectExists = (`elem` map fact [1 .. 9])}


stateFrom :: [EvidenceCommand] -> EvidenceState
stateFrom = foldl step emptyEvidenceState
    where
        step s c = either (error . ("fixture rejected: " <>) . show) (foldl applyEvent s) (decide ctx c s)


run :: [EvidenceCommand] -> EvidenceCommand -> Either [EvidenceError] [EvidenceEvent]
run given c = decide ctx c (stateFrom given)


registered :: [EvidenceCommand]
registered = [RegisterEvidence (evd 1) (input 'a'), RegisterEvidence (evd 2) (input 'b')]


expectEvidence :: EvidenceId -> EvidenceState -> IO Evidence
expectEvidence i s = maybe (fail ("evidence not found: " <> show i)) pure (findEvidence i s)


spec :: Spec
spec = do
    describe "ContentHash（DEC-005：SHA-256 の 16 進 64 桁）" $ do
        it "accepts 64 lowercase hex digits" $ shouldAccept (mkContentHash (T.replicate 64 "a"))
        it "normalizes upper case to lower case" $
            mkContentHash (T.replicate 64 "A") `shouldBe` mkContentHash (T.replicate 64 "a")
        it "rejects a short hash" $ mkContentHash "abc" `shouldBe` Left (InvalidContentHash "abc")
        it "rejects non-hex characters" $
            mkContentHash (T.replicate 64 "g") `shouldBe` Left (InvalidContentHash (T.replicate 64 "g"))
        it "rejects path traversal disguised as a hash" $
            mkContentHash ("../" <> T.replicate 61 "a")
                `shouldBe` Left (InvalidContentHash ("../" <> T.replicate 61 "a"))

    describe "RegisterEvidence（FR-EVD-001, FR-EVD-002, E1）" $ do
        it "registers evidence as current" $ do
            e <- expectEvidence (evd 1) (stateFrom registered)
            (evidenceStatus e, contentHash e, evidenceKind e) `shouldBe` (Current, hashOf 'a', Invoice)
        it "FR-EVD-001 retains the optional note through withdrawal" $ do
            e <-
                expectEvidence
                    (evd 1)
                    (stateFrom [RegisterEvidence (evd 1) (input 'a') {eiNote = Just "原本"}, WithdrawEvidence (evd 1) why])
            evidenceNote e `shouldBe` Just "原本"
        it "E1 rejects the same content registered twice and names the existing evidence" $
            run registered (RegisterEvidence (evd 3) (input 'a')) `shouldRejectWith` DuplicateEvidence (evd 1)
        it "E1 rejects the same content even after the original was withdrawn" $
            run (registered <> [WithdrawEvidence (evd 1) why]) (RegisterEvidence (evd 3) (input 'a'))
                `shouldRejectWith` DuplicateEvidence (evd 1)
        it "rejects a duplicate evidence id" $
            run registered (RegisterEvidence (evd 1) (input 'c')) `shouldRejectWith` DuplicateEvidenceId (evd 1)
        it "rejects an empty original name" $
            run [] (RegisterEvidence (evd 1) (input 'a') {eiOriginalName = " "})
                `shouldRejectWith` EmptyOriginalName
        it "rejects a negative size" $
            run [] (RegisterEvidence (evd 1) (input 'a') {eiSize = -1}) `shouldRejectWith` NegativeSize
        it "accepts an empty file (size 0)" $
            shouldAccept (run [] (RegisterEvidence (evd 1) (input 'a') {eiSize = 0}))
        it "finds evidence by content hash" $
            evidenceId <$> findEvidenceByHash (hashOf 'b') (stateFrom registered) `shouldBe` Just (evd 2)

    describe "SupersedeEvidence（FR-EVD-006, E2）：内容は置換せず、新しい証憑との関係を残す" $ do
        let
            s = registered <> [SupersedeEvidence (evd 1) (evd 2) (reason "訂正版を受領")]
        it "marks the old evidence as superseded by the new one with the reason" $ do
            e <- expectEvidence (evd 1) (stateFrom s)
            evidenceStatus e `shouldBe` Superseded (evd 2) (reason "訂正版を受領")
        it "keeps the old content and the new evidence current" $ do
            old <- expectEvidence (evd 1) (stateFrom s)
            new <- expectEvidence (evd 2) (stateFrom s)
            (contentHash old, evidenceStatus new) `shouldBe` (hashOf 'a', Current)
        it "rejects superseding with itself" $
            run registered (SupersedeEvidence (evd 1) (evd 1) why) `shouldRejectWith` SameEvidence (evd 1)
        it "rejects an unknown old evidence" $
            run registered (SupersedeEvidence (evd 9) (evd 2) why) `shouldRejectWith` EvidenceNotFound (evd 9)
        it "rejects an unknown new evidence" $
            run registered (SupersedeEvidence (evd 1) (evd 9) why) `shouldRejectWith` EvidenceNotFound (evd 9)
        it "rejects superseding an already superseded evidence" $
            run (s <> [RegisterEvidence (evd 3) (input 'c')]) (SupersedeEvidence (evd 1) (evd 3) why)
                `shouldRejectWith` NotCurrent (evd 1)
        it "rejects a non-current replacement" $
            run (registered <> [WithdrawEvidence (evd 2) why]) (SupersedeEvidence (evd 1) (evd 2) why)
                `shouldRejectWith` NotCurrent (evd 2)

    describe "WithdrawEvidence（E3）：誤登録は取り下げても記録と関連付けは残る" $ do
        let
            s =
                registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1), WithdrawEvidence (evd 1) (reason "別の取引の資料")]
        it "marks the evidence as withdrawn with the reason" $ do
            e <- expectEvidence (evd 1) (stateFrom s)
            evidenceStatus e `shouldBe` Withdrawn (reason "別の取引の資料")
        it "keeps existing links" $ map linkId (findLinksOf (fact 1) (stateFrom s)) `shouldBe` [lnk 1]
        it "rejects withdrawing twice" $
            run s (WithdrawEvidence (evd 1) why) `shouldRejectWith` NotCurrent (evd 1)
        it "rejects withdrawing an unknown evidence" $
            run s (WithdrawEvidence (evd 9) why) `shouldRejectWith` EvidenceNotFound (evd 9)

    describe "LinkEvidence（FR-EVD-004：多対多）" $ do
        it "links one evidence to several subjects" $ do
            let
                st =
                    stateFrom
                        (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1), LinkEvidence (lnk 2) (fact 2) (evd 1)])
            (map linkId (findLinksOf (fact 1) st), map linkId (findLinksOf (fact 2) st))
                `shouldBe` ([lnk 1], [lnk 2])
        it "links several evidences to one subject" $
            map
                linkedEvidence
                ( findLinksOf
                    (fact 1)
                    ( stateFrom
                        (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1), LinkEvidence (lnk 2) (fact 1) (evd 2)])
                    )
                )
                `shouldBe` [evd 1, evd 2]
        it "rejects an unknown subject" $
            run registered (LinkEvidence (lnk 1) (fact 99) (evd 1)) `shouldRejectWith` SubjectNotFound (fact 99)
        it "rejects evidence as the subject of evidence" $
            run registered (LinkEvidence (lnk 1) (RefEvidence (evd 2)) (evd 1))
                `shouldRejectWith` InvalidSubject (RefEvidence (evd 2))
        it "rejects an unknown evidence" $
            run registered (LinkEvidence (lnk 1) (fact 1) (evd 9)) `shouldRejectWith` EvidenceNotFound (evd 9)
        it "rejects linking a withdrawn evidence" $
            run (registered <> [WithdrawEvidence (evd 1) why]) (LinkEvidence (lnk 1) (fact 1) (evd 1))
                `shouldRejectWith` NotCurrent (evd 1)
        it "rejects linking a superseded evidence (link the new one instead)" $
            run (registered <> [SupersedeEvidence (evd 1) (evd 2) why]) (LinkEvidence (lnk 1) (fact 1) (evd 1))
                `shouldRejectWith` NotCurrent (evd 1)
        it "rejects the same subject and evidence linked twice" $
            run (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1)]) (LinkEvidence (lnk 2) (fact 1) (evd 1))
                `shouldRejectWith` AlreadyLinked (lnk 1)
        it "rejects a duplicate link id" $
            run (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1)]) (LinkEvidence (lnk 1) (fact 2) (evd 2))
                `shouldRejectWith` DuplicateLinkId (lnk 1)

    describe "DEC-005 SHA-256 の境界"
        $ it "accepts exactly 64 ASCII hexadecimal digits"
        $ checkCoverage
        $ forAll
            ( frequency
                [ (1, (,) True <$> vectorOf 64 (elements "09aAfF"))
                , (1, (,) False <$> elements [replicate 65 'a', replicate 64 'ａ', replicate 63 '0'])
                ]
            )
        $ \(valid, raw) ->
            cover 40 valid "valid hash" $
                cover 40 (not valid) "invalid hash" $
                    case mkContentHash (T.pack raw) of
                        Right _ -> valid
                        Left _ -> not valid

    describe "FR-EVD-004 FR-JNL-012 仕訳明細への関連付け" $ do
        it "can link to a stable journal line identifier" $ do
            let
                target = RefLine (LineId (mkId 25) 2)
            decide (EvidenceContext (== target)) (LinkEvidence (lnk 1) target (evd 1)) (stateFrom registered)
                `shouldSatisfy` (\case Right [EvidenceLinked link] -> linkSubject link == target; _ -> False)
        it "rejects clearing as a direct evidence target even if it exists" $ do
            let
                target = RefClearing (mkId 25)
            decide (EvidenceContext (const True)) (LinkEvidence (lnk 1) target (evd 1)) (stateFrom registered)
                `shouldBe` Left [InvalidSubject target]
        it "FR-TRC-005 retains a link's note independently of the revocation reason" $ do
            let
                st =
                    stateFrom
                        (registered <> [LinkEvidenceWithNote (lnk 1) (fact 1) (evd 1) "明細を確認", UnlinkEvidence (lnk 1) why])
            fmap (\link -> (linkNote link, linkStatus link)) (findLink (lnk 1) st)
                `shouldBe` Just (Just "明細を確認", Unlinked why)

    describe "E4 FR-EVD-003 FR-EVD-007 FR-EVD-008 AC-053" $ do
        it "distinguishes an out-of-scope record from a required record with missing evidence" $ do
            deriveEvidenceRequirementStatus False (fact 1) emptyEvidenceState `shouldBe` EvidenceNotApplicable
            deriveEvidenceRequirementStatus True (fact 1) emptyEvidenceState `shouldBe` NoEvidence
        it "reports altered and missing files against the affected evidence ids" $
            checkEvidence
                (Map.fromList [(evd 1, Altered (hashOf 'c')), (evd 2, Missing)])
                []
                (stateFrom registered)
                `shouldBe` [ Check.mkCheckResult "CHK-EVD-01" Check.Error [Check.Finding [RefEvidence (evd 1)]]
                           , Check.mkCheckResult "CHK-EVD-02" Check.Warning [Check.Finding [RefEvidence (evd 2)]]
                           , Check.notApplicable "CHK-EVD-03"
                           , Check.notApplicable "CHK-EVD-04"
                           ]
        it "does not treat a link or missing filesystem input as proof of integrity" $ do
            let
                st = stateFrom (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1)])
            filter
                ((== "CHK-EVD-04") . Check.checkId)
                (checkEvidence (Map.singleton (evd 1) NotHashed) [fact 1] st)
                `shouldBe` [ Check.mkCheckResult
                                "CHK-EVD-04"
                                Check.NotChecked
                                [Check.Finding [RefEvidence (evd 1)], Check.Finding [RefEvidence (evd 2)]]
                           ]
        it "reports only required records lacking both valid evidence and a waiver" $ do
            let
                st =
                    stateFrom
                        ( registered
                            <> [LinkEvidence (lnk 1) (fact 1) (evd 1), WaiveEvidence (lnk 2) (fact 2) NotRequired why]
                        )
            let
                files = Map.fromList [(evd 1, Intact), (evd 2, Intact)]
            filter ((== "CHK-EVD-03") . Check.checkId) (checkEvidence files [fact 1, fact 2, fact 3] st)
                `shouldBe` [Check.mkCheckResult "CHK-EVD-03" Check.Warning [Check.Finding [fact 3]]]
        it "reports every violation at once" $
            run registered (LinkEvidence (lnk 1) (fact 99) (evd 9))
                `shouldBe` Left [SubjectNotFound (fact 99), EvidenceNotFound (evd 9)]

    describe "UnlinkEvidence（FR-TRC-005：取消も履歴に残す）" $ do
        let
            s = registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1), UnlinkEvidence (lnk 1) (reason "誤った関連付け")]
        it "an unlinked link is no longer active on the subject" $
            findLinksOf (fact 1) (stateFrom s) `shouldBe` []
        it "the link stays as history with its reason" $
            linkStatus <$> findLink (lnk 1) (stateFrom s) `shouldBe` Just (Unlinked (reason "誤った関連付け"))
        it "allows linking the same pair again after unlinking" $
            shouldAccept (run s (LinkEvidence (lnk 2) (fact 1) (evd 1)))
        it "rejects unlinking twice" $
            run s (UnlinkEvidence (lnk 1) why) `shouldRejectWith` AlreadyUnlinked (lnk 1)
        it "rejects an unknown link" $
            run s (UnlinkEvidence (lnk 9) why) `shouldRejectWith` LinkNotFound (lnk 9)

    describe "WaiveEvidence（FR-EVD-007, FR-TRC-025）：不要・取得不能・未登録を区別する" $ do
        it "a subject without evidence or waiver is NoEvidence" $
            deriveSubjectEvidenceStatus (fact 1) (stateFrom registered) `shouldBe` NoEvidence
        it "a linked subject is Evidenced with its evidence" $
            deriveSubjectEvidenceStatus
                (fact 1)
                (stateFrom (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1)]))
                `shouldBe` Evidenced [evd 1]
        it "a waived subject keeps the kind and reason" $
            deriveSubjectEvidenceStatus
                (fact 1)
                (stateFrom [WaiveEvidence (lnk 1) (fact 1) Unobtainable (reason "紛失・再発行不可")])
                `shouldBe` Waived Unobtainable (reason "紛失・再発行不可")
        it "evidence found later takes precedence over an earlier waiver" $
            deriveSubjectEvidenceStatus
                (fact 1)
                ( stateFrom
                    ( registered
                        <> [WaiveEvidence (lnk 1) (fact 1) Unobtainable why, LinkEvidence (lnk 2) (fact 1) (evd 1)]
                    )
                )
                `shouldBe` Evidenced [evd 1]
        it "a revoked waiver no longer counts" $
            deriveSubjectEvidenceStatus
                (fact 1)
                (stateFrom [WaiveEvidence (lnk 1) (fact 1) NotRequired why, RevokeWaiver (lnk 1) why])
                `shouldBe` NoEvidence
        it "retains the revoked waiver and permits a new declaration with a fresh id" $ do
            let
                st =
                    stateFrom
                        [ WaiveEvidence (lnk 1) (fact 1) NotRequired why
                        , RevokeWaiver (lnk 1) (reason "再調査")
                        , WaiveEvidence (lnk 2) (fact 1) Unobtainable why
                        ]
            waiverStatus <$> findWaiver (lnk 1) st `shouldBe` Just (Revoked (reason "再調査"))
            deriveSubjectEvidenceStatus (fact 1) st `shouldBe` Waived Unobtainable why
        it "rejects waiving an already evidenced subject" $
            run
                (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1)])
                (WaiveEvidence (lnk 2) (fact 1) NotRequired why)
                `shouldRejectWith` SubjectAlreadyEvidenced (fact 1)
        it "rejects a second waiver for the same subject" $
            run
                [WaiveEvidence (lnk 1) (fact 1) NotRequired why]
                (WaiveEvidence (lnk 2) (fact 1) Unobtainable why)
                `shouldRejectWith` AlreadyWaived (lnk 1)
        it "rejects waiving an unknown subject" $
            run [] (WaiveEvidence (lnk 1) (fact 99) NotRequired why)
                `shouldRejectWith` SubjectNotFound (fact 99)
        it "rejects revoking an unknown waiver" $
            run [] (RevokeWaiver (lnk 1) why) `shouldRejectWith` WaiverNotFound (lnk 1)
        it "rejects revoking twice" $
            run
                [WaiveEvidence (lnk 1) (fact 1) NotRequired why, RevokeWaiver (lnk 1) why]
                (RevokeWaiver (lnk 1) why)
                `shouldRejectWith` AlreadyRevoked (lnk 1)
        it "waiver ids and link ids share one id space" $
            run
                (registered <> [LinkEvidence (lnk 1) (fact 1) (evd 1)])
                (WaiveEvidence (lnk 1) (fact 2) NotRequired why)
                `shouldRejectWith` DuplicateLinkId (lnk 1)
