-- | 例外的な削除（設計書 9.15, DEC-022・DEC-031, FR-RET-004, E-PRS-002）。
module Owl.Domain.RedactionSpec (spec) where

import Test.Hspec

import Owl.Domain.Preservation (ReleaseBlocker (..))
import Owl.Domain.Redaction
import Owl.Domain.Storage (StorageEvent (..))
import Support.Fixtures (day, mkId, reason)


ctx :: [ReleaseBlocker] -> RedactionContext
ctx blockers =
    RedactionContext
        { artifactOf = \e -> if e == mkId 1 then Just (mkId 50) else Nothing
        , blockersOn = \_ _ -> blockers
        , activeLocationsOf = const [mkId 20, mkId 21]
        }


spec :: Spec
spec =
    describe "9.15 FR-RET-004 原本の削除は保存義務を評価し直してから" $ do
        it "E-PRS-002 refuses while an obligation remains and returns no events" $
            decideRedaction
                (ctx [NoObligationEstablished])
                (RedactOriginal (mkId 1) (reason "本人の求め") (day 2040 1 1))
                emptyRedactions
                `shouldBe` Left [ObligationActive [NoObligationEstablished]]
        it "redacts the original and removes every active location in one decision, with the same reason" $
            decideRedaction (ctx []) (RedactOriginal (mkId 1) (reason "期限後") (day 2040 1 1)) emptyRedactions
                `shouldBe` Right
                    ( [OriginalRedacted (mkId 1) (mkId 50) (reason "期限後") (day 2040 1 1) [mkId 20, mkId 21]]
                    , [LocationRemoved (mkId 20) (reason "期限後"), LocationRemoved (mkId 21) (reason "期限後")]
                    )
        it "rejects an unknown evidence and a second redaction" $ do
            decideRedaction (ctx []) (RedactOriginal (mkId 2) (reason "x") (day 2040 1 1)) emptyRedactions
                `shouldBe` Left [EvidenceNotFound (mkId 2)]
            let
                redacted = applyEvent emptyRedactions (OriginalRedacted (mkId 1) (mkId 50) (reason "期限後") (day 2040 1 1) [])
            isRedacted (mkId 50) redacted `shouldBe` True
            decideRedaction (ctx []) (RedactOriginal (mkId 1) (reason "x") (day 2040 1 1)) redacted
                `shouldBe` Left [AlreadyRedacted (mkId 1)]
