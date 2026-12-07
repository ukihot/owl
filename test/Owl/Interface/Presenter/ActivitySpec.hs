-- | プレゼンター：画面の遷移を待つ間の処理中の表示（UX-019, NFR-LOC-001）。
module Owl.Interface.Presenter.ActivitySpec (spec) where

import Data.List (nub)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (NominalDiffTime, UTCTime (..), addUTCTime)
import Test.Hspec

import Data.Text qualified as T

import Owl.Interface.Catalog.Activity (Activity (..))
import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Presenter.Activity


t0 :: UTCTime
t0 = UTCTime (fromGregorian 2027 1 4) 0


-- | @t0@ から待ち、@waited@ 秒後に表示した行。
waitedFor :: Language -> NominalDiffTime -> Activity -> ActivityRow
waitedFor lang waited activity = presentActivity lang (addUTCTime waited t0) 0 (activity, t0)


spec :: Spec
spec = describe "presentActivity" $ do
    it "names each activity differently, in each language" $
        mapM_
            ( \lang -> do
                let
                    lines' = map (activityLine . waitedFor lang 0) [minBound .. maxBound]
                nub lines' `shouldBe` lines'
                lines' `shouldNotContain` [mempty]
            )
            [English, Japanese]
    it "speaks the chosen language" $ do
        activityLine (waitedFor English 0 SavingSettings) `shouldBe` "saving settings"
        activityLine (waitedFor Japanese 0 SavingSettings) `shouldBe` "設定を保存中"
    it "adds the whole seconds waited, from one second on" $ do
        activityLine (waitedFor Japanese 0.999 RecordingTransaction) `shouldBe` "取引を記録中"
        activityLine (waitedFor Japanese 1 RecordingTransaction) `shouldBe` "取引を記録中 · 1 秒"
        activityLine (waitedFor English 3.7 CreatingBook) `shouldBe` "creating the book · 3s"
    it "shows no negative wait when the screen's clock is behind the start" $
        activityLine (waitedFor English (-2) ReversingJournal) `shouldBe` "reversing the journal"
    it "turns a spinner with the frame" $ do
        let
            glyphs = [activityGlyph (presentActivity English t0 f (CreatingBook, t0)) | f <- [0 .. 3]]
        length (nub glyphs) `shouldBe` 4
        glyphs `shouldNotContain` [mempty]
        all ((== 1) . T.length) glyphs `shouldBe` True
