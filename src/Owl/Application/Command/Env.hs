{- | ユースケースの実行文脈と結果（設計書 10.3）。

アプリケーション層は純粋に保つ。時計・主体・新しい識別子は外から値として受け取り、
保存すべき Tx は結果として返す（保存そのものは Infrastructure の責務）。
-}
module Owl.Application.Command.Env
    ( IdSupply
    , mkIdSupply
    , txIdOf
    , freshId
    , CommandEnv (..)
    , factKnowledge
    , Committed (..)
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import Data.Time.LocalTime (TimeZone, localDay, utcToLocalTime)
import Data.UUID.Types (UUID)

import Owl.Domain.Book (BookState, TxHeader)
import Owl.Domain.Event (DomainEvent)
import Owl.Domain.Fact (KnowledgeInput (..))
import Owl.Domain.Shared.Actor (Actor)
import Owl.Domain.Shared.Id (Id (..), Kind (..))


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


data CommandEnv = CommandEnv
    { envActor :: Actor
    , envRecordedAt :: UTCTime
    , envBookZone :: TimeZone
    -- ^ 記録日時における帳簿の時間帯（夏時間を含むオフセット）。
    , envIds :: IdSupply
    }


factKnowledge :: CommandEnv -> Maybe Day -> KnowledgeInput
factKnowledge env = KnowledgeInput (localDay (utcToLocalTime (envBookZone env) (envRecordedAt env)))


-- | 確定した一つの Tx と、その適用後の状態、利用者への応答。
data Committed r = Committed
    { committedTx :: TxHeader
    , committedEvents :: NonEmpty DomainEvent
    , committedState :: BookState
    , committedResponse :: r
    }
    deriving stock (Eq, Functor, Show)
