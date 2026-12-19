{- | ユースケースの実行文脈と結果（設計書 10.3）。

アプリケーション層は純粋に保つ。時計・主体・新しい識別子は外から値として受け取り、
保存すべき Tx は結果として返す（保存そのものは Infrastructure の責務）。
-}
module Application.Command.Env
    ( IdSupply
    , mkIdSupply
    , txIdOf
    , freshId
    , CommandEnv (..)
    , noApproval
    , factKnowledge
    , Committed (..)
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import Data.Time.LocalTime (TimeZone, localDay, utcToLocalTime)
import Data.UUID.Types (UUID)

import Domain.Actor.Approval (ApprovedBy, PasskeyAssertion)
import Domain.Actor.Registry (PasskeyEvidence)
import Domain.Book (BookState, TxHeader)
import Domain.Event (DomainEvent)
import Domain.Fact (KnowledgeInput (..))
import Domain.Membership (OrganizationFounder, PeerId)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Digest (Digest, HashPurpose (..), sha256)
import Domain.Shared.Id (Id (..), Kind (..))


{- | 新しい識別子の供給。番号から UUID を返す全域関数として持つ（取り出しが失敗しない）。
番号 0 は Tx の識別子、1 以降は記録の識別子に使う。Infrastructure が UUIDv7 で作る。
-}
newtype IdSupply = IdSupply (Int -> UUID)


mkIdSupply :: (Int -> UUID) -> IdSupply
mkIdSupply = IdSupply


txIdOf :: CommandEnv -> Id 'KTx
txIdOf env = let IdSupply f = envIds env in Id (f 0)


-- | 記録に使う n 番目（1 以上）の新しい識別子。Tx の識別子とは重ならない。
freshId :: Int -> CommandEnv -> Id k
freshId n env = let IdSupply f = envIds env in Id (f (max 1 n))


data CommandEnv = CommandEnv {
    envActor :: Actor
    , envRecordedAt :: UTCTime
    , envBookZone :: TimeZone
    -- ^ 記録日時における帳簿の時間帯（夏時間を含むオフセット）。
    , envIds :: IdSupply
    , envPeer :: PeerId
    -- ^ この Tx を作る端末（Membership の判断と Tx の作者）。
    , envFounder :: Maybe OrganizationFounder
    -- ^ 帳簿の作成時に組織を作る端末の公開鍵。作成以外では使わない。
    , envApproval :: Maybe ApprovedBy
    -- ^ この Tx の承認（検証済み。下書きでは 'Domain.Actor.Approval.draftApproval'）
    , envCredentialProofs :: [PasskeyEvidence]
    -- ^ 足すパスキーの所有の証明（Tx に記録する）
    , envProofAssertions :: [PasskeyAssertion 'CredentialProofPurpose]
    -- ^ 所有の証明の検証済みの事実
    , envProofDigest :: Digest 'CredentialProofPurpose
    -- ^ この Tx の ProofDigest（基盤が正規化した Tx から作る）
    , envDraft :: Bool
    -- ^ 下書きの判断（承認・証明の対象を決めるため）。確定では偽
    }


-- | 承認・証明のない通常の文脈の既定値。
noApproval
    :: ( Maybe ApprovedBy
       , [PasskeyEvidence]
       , [PasskeyAssertion 'CredentialProofPurpose]
       , Digest 'CredentialProofPurpose
       , Bool
       )
noApproval = (Nothing, [], [], sha256 "", False)


factKnowledge :: CommandEnv -> Maybe Day -> KnowledgeInput
factKnowledge env = KnowledgeInput (localDay (utcToLocalTime (envBookZone env) (envRecordedAt env)))


-- | 確定した一つの Tx と、その適用後の状態、利用者への応答。
data Committed r = Committed {
    committedTx :: TxHeader
    , committedEvents :: NonEmpty DomainEvent
    , committedState :: BookState
    , committedCredentialProofs :: [PasskeyEvidence]
    , committedResponse :: r
    }
    deriving stock (Eq, Functor, Show)
