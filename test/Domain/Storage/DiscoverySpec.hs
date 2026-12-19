-- | 所在の共有と Discovery Lease（設計書 6.21.5、Phase 12 T12-02）。
module Domain.Storage.DiscoverySpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (NominalDiffTime, UTCTime (..), addUTCTime, secondsToDiffTime)
import Test.Hspec
import Test.QuickCheck

import Data.ByteString qualified as BS

import Domain.Shared.Digest (ContentHash, sha256Text)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Storage.Discovery
import Support.Fixtures (mkId)


org :: Id 'KOrganization
org = mkId 100


book :: Id 'KBook
book = mkId 101


storage, otherStorage :: Id 'KStorage
storage = mkId 102
otherStorage = mkId 103


me, other, third :: Id 'KPeer
me = mkId 1
other = mkId 2
third = mkId 3


t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 6 1) (secondsToDiffTime 36000)


at :: NominalDiffTime -> UTCTime
at seconds = addUTCTime seconds t0


scope :: LeaseScope
scope = LeaseScope org book storage


lease :: Id 'KPeer -> Int -> NominalDiffTime -> NominalDiffTime -> DiscoveryLease
lease holder generation issued expires =
    case mkDiscoveryLease scope holder (fromIntegral generation) (at issued) (at expires) of
        Just made -> made
        Nothing -> error "lease fixture"


decide
    :: UTCTime -> Maybe RescanReason -> [DiscoveryLease] -> Either DiscoveryError DiscoveryDecision
decide now reason known = decideDiscovery now 3600 reason me scope known


spec :: Spec
spec = do
    describe "Discovery Lease の判定（6.21.5 T12-02）" $ do
        it "Lease がなければ世代 1 で担当になる" $
            decide t0 Nothing [] `shouldBe` Right (ScanUnderLease (lease me 1 0 3600))
        it "他端末の有効な Lease があれば待つ（同じ保存先を重複して走査しない）" $
            decide t0 Nothing [lease other 3 (-60) 3540]
                `shouldBe` Right (WaitForLease (lease other 3 (-60) 3540))
        it "期限が切れた Lease は次の世代で引き継ぐ" $
            decide t0 Nothing [lease other 3 (-7200) (-60)]
                `shouldBe` Right (ScanUnderLease (lease me 4 0 3600))
        it "古い世代の Lease は期限内でも新しい世代に負ける" $
            decide t0 Nothing [lease other 2 (-60) 3540, lease third 5 (-7200) (-60)]
                `shouldBe` Right (ScanUnderLease (lease me 6 0 3600))
        it "自分の Lease は残りが十分ならそのまま使う（世代を進めない）" $
            decide t0 Nothing [lease me 2 (-60) 3540]
                `shouldBe` Right (ScanUnderLease (lease me 2 (-60) 3540))
        it "自分の Lease の残りが少なければ次の世代で更新する" $
            decide t0 Nothing [lease me 2 (-3500) 100]
                `shouldBe` Right (ScanUnderLease (lease me 3 0 3600))
        it "再探索の理由があれば他端末の Lease があっても走査できる" $
            mapM_
                ( \reason ->
                    decide t0 (Just reason) [lease other 1 (-60) 3540]
                        `shouldBe` Right (ScanDespiteLease reason (lease other 1 (-60) 3540))
                )
                [IndexStale, PreviousScanFailed, ConfigurationChanged, UserRequested, RecheckRequired]
        it "別の保存先・帳簿・組織の Lease は判定に入れない" $ do
            let
                foreignLease =
                    case mkDiscoveryLease (LeaseScope org book otherStorage) other 9 (at (-60)) (at 3540) of
                        Just made -> made
                        Nothing -> error "foreign lease"
            decide t0 Nothing [foreignLease] `shouldBe` Right (ScanUnderLease (lease me 1 0 3600))
        it "未来に発行された Lease は時計のずれの範囲を超えたら信用しない" $
            decide t0 Nothing [lease other 1 3600 7200]
                `shouldBe` Right (ScanUnderLease (lease me 2 0 3600))
        it "同じ世代で担当が食い違う Lease はどちらも信用せず次の世代で引き継ぐ" $
            decide t0 Nothing [lease other 2 (-60) 3540, lease third 2 (-60) 3540]
                `shouldBe` Right (ScanUnderLease (lease me 3 0 3600))
        it "希望する期間が短すぎる・長すぎる場合は拒否する" $ do
            decideDiscovery t0 10 Nothing me scope [] `shouldBe` Left (LeaseDurationInvalid 10)
            decideDiscovery t0 (24 * 3600) Nothing me scope []
                `shouldBe` Left (LeaseDurationInvalid (24 * 3600))
        it "不正な Lease（期限が発行以前・長すぎる・世代 0）は作れない" $ do
            mkDiscoveryLease scope me 1 t0 t0 `shouldBe` Nothing
            mkDiscoveryLease scope me 1 t0 (at (24 * 3600)) `shouldBe` Nothing
            mkDiscoveryLease scope me 0 t0 (at 3600) `shouldBe` Nothing
        it "署名対象は組織・帳簿・保存先・担当・世代・期間をすべて含む" $ do
            let
                base = leaseMessage (lease me 1 0 3600)
            base `shouldSatisfy` BS.isPrefixOf "21:owl/discovery-lease/1"
            leaseMessage (lease other 1 0 3600) `shouldNotBe` base
            leaseMessage (lease me 2 0 3600) `shouldNotBe` base
            leaseMessage (lease me 1 0 7200) `shouldNotBe` base
        it "有効な他端末の Lease がある間は、理由なしでは担当にならない" $
            property $ \(Positive generation) (NonNegative issuedAgo) ->
                let
                    ago = (issuedAgo :: Int) `mod` 3500
                    known =
                        [ lease
                            other
                            generation
                            (negate (fromIntegral ago))
                            (3600 - fromIntegral ago)
                        ]
                in
                    case decide t0 Nothing known of
                        Right (WaitForLease _) -> True
                        _ -> False

    describe "候補の絞り込み（6.21.5 T12-02）" $ do
        it "全体のハッシュが一致した候補だけを同一と確定する" $ do
            let
                result = narrowCandidates wanted [partialOnly, fullMatch]
            identified result `shouldBe` Just fullMatch
        it "部分ハッシュだけでは同一としない" $ do
            let
                result = narrowCandidates wanted [partialOnly]
            identified result `shouldBe` Nothing
            narrowed result `shouldBe` [partialOnly]
        it "大きさ・メディアタイプ・部分ハッシュ・全体のハッシュが違う候補は除く" $ do
            let
                result =
                    narrowCandidates
                        wanted
                        [ candidate "size" (Just 999) (Just "application/pdf") (Just "part") (Just original)
                        , candidate "media" (Just 100) (Just "image/png") (Just "part") (Just original)
                        , candidate "partial" (Just 100) (Just "application/pdf") (Just "other") (Just original)
                        , candidate "full" (Just 100) (Just "application/pdf") (Just "part") (Just wrong)
                        ]
            narrowed result `shouldBe` []
            identified result `shouldBe` Nothing
        it "分からない項目では候補を除かない" $ do
            let
                unknown = candidate "unknown" Nothing Nothing Nothing Nothing
                result = narrowCandidates wanted [unknown]
            narrowed result `shouldBe` [unknown]
            identified result `shouldBe` Nothing
        it "登録済みの所在・既知の索引の順に優先する" $ do
            let
                plain = candidate "plain" (Just 100) Nothing Nothing Nothing
                indexed = (candidate "indexed" (Just 100) Nothing Nothing Nothing) {candidateIndexed = True}
                registered =
                    (candidate "registered" (Just 100) Nothing Nothing Nothing) {
                        candidateRegistered = True
                        }
                result = narrowCandidates wanted [plain, indexed, registered]
            map candidateLocator (narrowed result) `shouldBe` ["registered", "indexed", "plain"]
        it "全体のハッシュが一致する候補が複数あれば確定しない" $ do
            let
                twin = fullMatch {candidateLocator = "twin"}
                result = narrowCandidates wanted [fullMatch, twin]
            identified result `shouldBe` Nothing
            length (narrowed result) `shouldBe` 2
    where
        original, wrong :: ContentHash
        original = sha256Text "原本"
        wrong = sha256Text "別の内容"
        wanted :: WantedOriginal
        wanted =
            WantedOriginal {
                wantedSize = Just 100
                , wantedMediaType = Just "application/pdf"
                , wantedPartialHash = Just "part"
                , wantedFullHash = original
                }
        candidate :: Text -> Maybe Integer -> Maybe Text -> Maybe Text -> Maybe ContentHash -> Candidate
        candidate locator size media partial full =
            Candidate {
                candidateLocator = locator
                , candidateSize = size
                , candidateMediaType = media
                , candidatePartialHash = partial
                , candidateFullHash = full
                , candidateRegistered = False
                , candidateIndexed = False
                }
        partialOnly :: Candidate
        partialOnly = candidate "partial-only" (Just 100) (Just "application/pdf") (Just "part") Nothing
        fullMatch :: Candidate
        fullMatch = candidate "full-match" (Just 100) (Just "application/pdf") (Just "part") (Just original)
