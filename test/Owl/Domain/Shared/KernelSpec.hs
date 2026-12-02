-- | 共有カーネル：参照・主体・検証結果（設計書 5.4〜5.6, DEC-014）。
module Owl.Domain.Shared.KernelSpec (spec) where

import Test.Hspec

import Data.UUID.Types qualified as UUID

import Owl.Domain.Shared.Actor
import Owl.Domain.Shared.Check
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Ref


u :: UUID.UUID
u = UUID.fromWords64 0x0195a3e81b2c7d40 0x8e6f9a1bf03d9a1c


spec :: Spec
spec = do
    describe "5.5 EntityRef の表示" $ do
        it "shows an evidence ref with its prefix" $
            displayRef (RefEvidence (Id u)) `shouldBe` "EVD-f03d9a1c"
        it "shows a journal line as entry/line" $
            displayRef (RefLine (LineId (Id u) 2)) `shouldBe` "JE-f03d9a1c/2"
        it "shows a fact ref" $ displayRef (RefFact (Id u)) `shouldBe` "EVT-f03d9a1c"
        it "shows a decision ref" $ displayRef (RefDecision (Id u)) `shouldBe` "DEC-f03d9a1c"
        it "refs of different kinds with the same UUID are different" $
            RefFact (Id u) `shouldNotBe` RefDecision (Id u)

    describe "5.4 Actor" $ do
        it "accepts a user name" $ mkUser "owner" `shouldBe` Right (User "owner")
        it "trims the user name" $ mkUser "  owner \n" `shouldBe` Right (User "owner")
        it "rejects an empty user name" $ mkUser "" `shouldBe` Left EmptyActorName
        it "rejects a whitespace-only user name" $ mkUser " \t" `shouldBe` Left EmptyActorName

    describe "DEC-014 検証結果の 6 値" $ do
        it "no findings means Passed regardless of severity" $ do
            checkStatus (mkCheckResult "CHK-INT-01" Error []) `shouldBe` Passed
            checkStatus (mkCheckResult "CHK-EVD-03" Warning []) `shouldBe` Passed
        it "findings take the check's severity" $ do
            checkStatus (mkCheckResult "CHK-INT-01" Error [Finding [RefFact (Id u)]]) `shouldBe` Error
            checkStatus (mkCheckResult "CHK-EVD-03" Warning [Finding []]) `shouldBe` Warning
            checkStatus (mkCheckResult "CHK-OPN-01" Info [Finding []]) `shouldBe` Info
        it "NotChecked and NotApplicable are explicit and never Passed" $ do
            checkStatus (notChecked "CHK-EVD-04") `shouldBe` NotChecked
            checkStatus (notApplicable "CHK-REC-01") `shouldBe` NotApplicable
        it "only Error blocks closing" $
            map isBlocking [Passed, Info, Warning, Error, NotChecked, NotApplicable]
                `shouldBe` [False, False, False, True, False, False]
        it "Warning and NotChecked require an acknowledgement (AC-048)" $
            map requiresAcknowledgement [Passed, Info, Warning, Error, NotChecked, NotApplicable]
                `shouldBe` [False, False, True, False, True, False]
        it "keeps the check id and findings" $ do
            let
                r = mkCheckResult "CHK-INT-06" Error [Finding [RefFact (Id u)]]
            (checkId r, checkFindings r) `shouldBe` ("CHK-INT-06", [Finding [RefFact (Id u)]])
