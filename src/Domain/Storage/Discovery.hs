{- | 所在の共有と探索の分担（設計書 6.21.5、Phase 12 T12-02）。

同じ保存先（Storage ID で同一と判定する。ST6）を複数の端末が使うとき、
同じ内容を何度も走査しないよう、探索の担当を署名付きの一時的な割り当て
（Discovery Lease）で決める。Lease は性能のための仕組みであり、
保存の責任者を表さない。期限が切れたら他の端末が次の世代で引き継ぐ。

署名と、その検証（担当端末の公開鍵・Membership）は基盤が行い、
ここでは検証済みの Lease を事実として受け取って判定だけを行う。
候補の絞り込みもここで判断し、同一性は全体のハッシュでだけ確定する。
-}
module Domain.Storage.Discovery
    ( -- * Discovery Lease
      LeaseScope (..)
    , DiscoveryLease
    , mkDiscoveryLease
    , leaseScope
    , leaseHolder
    , leaseGeneration
    , leaseIssuedAt
    , leaseExpiresAt
    , leaseMessage
    , minLeaseLength
    , maxLeaseLength
    , clockSkewAllowance
    , RescanReason (..)
    , DiscoveryDecision (..)
    , DiscoveryError (..)
    , decideDiscovery
    , isLeaseCurrent

      -- * 候補の絞り込み
    , WantedOriginal (..)
    , Candidate (..)
    , Narrowing (..)
    , narrowCandidates
    )
where

import Data.ByteString (ByteString)
import Data.Data (Data)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Word (Word64)
import GHC.Generics (Generic)

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Shared.Digest (ContentHash, frameFields)
import Domain.Shared.Id (Id (..), Kind (..))
import Domain.Storage.Provider (StorageId)


-- | Lease の範囲。組織・帳簿・保存先をすべて含め、別の帳簿の Lease を流用できないようにする。
data LeaseScope = LeaseScope {
    scopeOrganization :: Id 'KOrganization
    , scopeBook :: Id 'KBook
    , scopeStorage :: StorageId
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 署名付きの一時的な割り当ての内容（署名そのものは基盤が持つ）。
data DiscoveryLease = DiscoveryLease {
    leaseScope :: LeaseScope
    , leaseHolder :: Id 'KPeer
    , leaseGeneration :: Word64
    , leaseIssuedAt :: UTCTime
    , leaseExpiresAt :: UTCTime
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | Lease の最短の期間。短すぎると走査の途中で期限が切れて重複する。
minLeaseLength :: NominalDiffTime
minLeaseLength = 60


-- | Lease の最長の期間。担当端末が止まっても、この期間で引き継げる。
maxLeaseLength :: NominalDiffTime
maxLeaseLength = 4 * 3600


-- | 端末の時計のずれの許容。これを超えて未来に発行された Lease は信用しない。
clockSkewAllowance :: NominalDiffTime
clockSkewAllowance = 300


mkDiscoveryLease
    :: LeaseScope -> Id 'KPeer -> Word64 -> UTCTime -> UTCTime -> Maybe DiscoveryLease
mkDiscoveryLease scope holder generation issued expires
    | generation >= 1
    , let
        length' = diffUTCTime expires issued
    , minLeaseLength <= length' && length' <= maxLeaseLength =
        Just (DiscoveryLease scope holder generation issued expires)
    | otherwise = Nothing


{- | 担当端末が署名する内容。範囲・担当・世代・期間を境界付きで連結するので、
どれか一つでも変えれば署名が合わなくなる。
-}
leaseMessage :: DiscoveryLease -> ByteString
leaseMessage lease =
    TE.encodeUtf8 . frameFields $
        [ "owl/discovery-lease/1"
        , idText (scopeOrganization (leaseScope lease))
        , idText (scopeBook (leaseScope lease))
        , idText (scopeStorage (leaseScope lease))
        , idText (leaseHolder lease)
        , T.show (leaseGeneration lease)
        , T.pack (iso8601Show (leaseIssuedAt lease))
        , T.pack (iso8601Show (leaseExpiresAt lease))
        ]
    where
        idText (Id uuid) = UUID.toText uuid


-- | Lease があっても再探索を許す理由（6.21.5）。
data RescanReason
    = -- | 索引が古い
      IndexStale
    | -- | 前回の探索が失敗した
      PreviousScanFailed
    | -- | 構成が変わった
      ConfigurationChanged
    | -- | 利用者が要求した
      UserRequested
    | -- | ハッシュや保存状態の再確認が必要
      RecheckRequired
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


data DiscoveryDecision
    = -- | 自分が担当として走査する。Lease を告知する（更新した場合は新しい世代）
      ScanUnderLease DiscoveryLease
    | -- | 他端末の Lease があるが、理由があって再探索する。担当は移らない
      ScanDespiteLease RescanReason DiscoveryLease
    | -- | 他端末が担当なので待つ
      WaitForLease DiscoveryLease
    deriving stock (Data, Eq, Generic, Show)


data DiscoveryError
    = -- | 希望する Lease の期間が範囲外
      LeaseDurationInvalid NominalDiffTime
    deriving stock (Data, Eq, Generic, Show)


{- | 探索の担当を判定する。@known@ は基盤が署名を検証した Lease の一覧で、
別の範囲のものはここで除く。世代が最も新しい Lease だけが効き、
同じ世代で担当が食い違う場合はどちらも信用せず、次の世代で引き継ぐ。
-}
decideDiscovery
    :: UTCTime
    -- ^ 現在時刻（自端末の時計）
    -> NominalDiffTime
    -- ^ 希望する Lease の期間
    -> Maybe RescanReason
    -> Id 'KPeer
    -- ^ 自端末
    -> LeaseScope
    -> [DiscoveryLease]
    -> Either DiscoveryError DiscoveryDecision
decideDiscovery now duration reason self scope known
    | duration < minLeaseLength || duration > maxLeaseLength =
        Left (LeaseDurationInvalid duration)
    | otherwise = Right case current of
        Just lease
            | leaseHolder lease == self ->
                if diffUTCTime (leaseExpiresAt lease) now * 2 >= duration
                    then ScanUnderLease lease
                    else claim
            | Just why <- reason -> ScanDespiteLease why lease
            | otherwise -> WaitForLease lease
        Nothing -> claim
    where
        inScope = filter ((== scope) . leaseScope) known
        maxGeneration = maximum (0 : map leaseGeneration inScope)
        -- 効いている Lease：最も新しい世代で、期限内で、未来に発行されていないもの。
        -- 同じ世代で担当が食い違うものが複数あれば、どちらも信用しない。
        current = case filter isCurrent inScope of
            [lease] -> Just lease
            _ -> Nothing
        isCurrent lease =
            leaseGeneration lease == maxGeneration
                && leaseIssuedAt lease <= addUTCTime clockSkewAllowance now
                && now < leaseExpiresAt lease
        claim = ScanUnderLease claimed
        claimed =
            DiscoveryLease
                scope
                self
                (maxGeneration + 1)
                now
                (addUTCTime duration now)


-- | その Lease が今も効いているか（最も新しい世代で、期限内）。
isLeaseCurrent :: UTCTime -> DiscoveryLease -> [DiscoveryLease] -> Bool
isLeaseCurrent now lease known =
    leaseGeneration lease == maximum (0 : map leaseGeneration inScope)
        && leaseIssuedAt lease <= addUTCTime clockSkewAllowance now
        && now < leaseExpiresAt lease
        && length (filter ((== leaseGeneration lease) . leaseGeneration) inScope) == 1
    where
        inScope = filter ((== leaseScope lease) . leaseScope) known


-- 候補の絞り込み ---------------------------------------------------------------

-- | 探している原本。全体のハッシュだけが同一性を確定する。
data WantedOriginal = WantedOriginal {
    wantedSize :: Maybe Integer
    , wantedMediaType :: Maybe Text
    , -- 部分ハッシュの 16 進。候補の絞り込みにだけ使う
      wantedPartialHash :: Maybe Text
    , wantedFullHash :: ContentHash
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 保存先で見つけた候補。分からない項目は 'Nothing'（除く理由にはしない）。
data Candidate = Candidate {
    -- 保存先の中での場所（表示・取得のため。識別子ではない）
    candidateLocator :: Text
    , candidateSize :: Maybe Integer
    , candidateMediaType :: Maybe Text
    , candidatePartialHash :: Maybe Text
    , candidateFullHash :: Maybe ContentHash
    , -- 登録済みの所在である
      candidateRegistered :: Bool
    , -- 既知の索引にある
      candidateIndexed :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


data Narrowing = Narrowing {
    -- 残った候補（登録済みの所在 → 既知の索引 → 大きさ → メディアタイプ →
    -- 部分ハッシュ → 全体のハッシュの一致の順に優先）
    narrowed :: [Candidate]
    , -- 全体のハッシュが一致する候補がちょうど一つだけあるとき、その候補
      identified :: Maybe Candidate
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 候補を絞り込む（6.21.5）。分かっている項目が食い違う候補は除き、
分からない項目では除かない。部分ハッシュの一致だけでは同一としない。
-}
narrowCandidates :: WantedOriginal -> [Candidate] -> Narrowing
narrowCandidates wanted candidates =
    Narrowing {
        narrowed = sortOn (Down . priority) kept
        , identified = case filter fullMatch kept of
            [only] -> Just only
            _ -> Nothing
        }
    where
        kept = filter plausible candidates
        plausible candidate =
            agrees wantedSize candidateSize candidate
                && agrees wantedMediaType candidateMediaType candidate
                && agrees wantedPartialHash candidatePartialHash candidate
                && maybe True (== wantedFullHash wanted) (candidateFullHash candidate)
        agrees :: Eq a => (WantedOriginal -> Maybe a) -> (Candidate -> Maybe a) -> Candidate -> Bool
        agrees want have candidate =
            maybe True (\expected -> maybe True (== expected) (have candidate)) (want wanted)
        fullMatch candidate = candidateFullHash candidate == Just (wantedFullHash wanted)
        -- 試す順序は 6.21.5 の絞り込みの順（登録済み所在から）を重みにする。
        -- 全体のハッシュの一致による特定は identified で別に示す。
        priority candidate =
            sum
                [ weight 32 (candidateRegistered candidate)
                , weight 16 (candidateIndexed candidate)
                , weight 8 (matches wantedSize candidateSize candidate)
                , weight 4 (matches wantedMediaType candidateMediaType candidate)
                , weight 2 (matches wantedPartialHash candidatePartialHash candidate)
                , weight 1 (fullMatch candidate)
                ]
        weight :: Int -> Bool -> Int
        weight n yes = if yes then n else 0
        matches :: Eq a => (WantedOriginal -> Maybe a) -> (Candidate -> Maybe a) -> Candidate -> Bool
        matches want have candidate =
            maybe False (\expected -> have candidate == Just expected) (want wanted)
