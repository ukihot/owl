{- | 例外的な削除（設計書 9.15, DEC-022, DEC-031）のドメインの判断。

確定した記録は変えない。原本の削除は、保存義務を評価し直して削除できる場合（6.20.6 canRelease）だけ許し、
削除の宣言（'OriginalRedacted'）と、原本のすべての所在の削除（'LocationRemoved'）を一つの判断として返す。
削除の宣言は評価の結果（妨げる理由がないこと）を持つ。原本の実体の削除は Infrastructure が宣言の後で行う。

自由記述の値（摘要・取引先名など）の抹消は、値を Tx から分けて保存する形式（9.15.1、Canonical Store）が前提なので、
ここでは扱わない。
-}
module Owl.Domain.Redaction
    ( RedactionCommand (..)
    , RedactionEvent (..)
    , RedactionError (..)
    , RedactionState
    , emptyRedactions
    , isRedacted
    , redactedArtifacts
    , RedactionContext (..)
    , decideRedaction
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Set (Set)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Set qualified as Set

import Owl.Domain.Preservation (ReleaseBlocker)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Reason (Reason)
import Owl.Domain.Storage (LocationId, StorageEvent (..))


data RedactionCommand
    = -- | 証憑の原本を削除する。保存義務を評価し直す日
      RedactOriginal (Id 'KEvidence) Reason Day
    deriving stock (Data, Eq, Generic, Show)


data RedactionEvent
    = -- | 削除した原本・理由・評価した日・削除した所在
      OriginalRedacted (Id 'KEvidence) (Id 'KArtifact) Reason Day [LocationId]
    deriving stock (Data, Eq, Generic, Show)


data RedactionError
    = EvidenceNotFound (Id 'KEvidence)
    | AlreadyRedacted (Id 'KEvidence)
    | -- | 保存義務が続く（E-PRS-002 ObligationActive）
      ObligationActive [ReleaseBlocker]
    deriving stock (Data, Eq, Generic, Show)


newtype RedactionState = RedactionState (Set (Id 'KArtifact))
    deriving stock (Data, Eq, Generic, Show)


emptyRedactions :: RedactionState
emptyRedactions = RedactionState Set.empty


isRedacted :: Id 'KArtifact -> RedactionState -> Bool
isRedacted a (RedactionState s) = Set.member a s


redactedArtifacts :: RedactionState -> Set (Id 'KArtifact)
redactedArtifacts (RedactionState s) = s


data RedactionContext = RedactionContext
    { artifactOf :: Id 'KEvidence -> Maybe (Id 'KArtifact)
    , blockersOn :: Day -> Id 'KEvidence -> [ReleaseBlocker]
    , activeLocationsOf :: Id 'KEvidence -> [LocationId]
    }


{- | 削除の判断（集約横断。保存義務・所在・証憑を一つの判断にする）。
保存義務の評価で妨げる理由が一つでもあれば、何も返さない。
-}
decideRedaction
    :: RedactionContext
    -> RedactionCommand
    -> RedactionState
    -> Either [RedactionError] ([RedactionEvent], [StorageEvent])
decideRedaction context (RedactOriginal e r today) state = case artifactOf context e of
    Nothing -> Left [EvidenceNotFound e]
    Just artifact
        | isRedacted artifact state -> Left [AlreadyRedacted e]
        | blockers@(_ : _) <- blockersOn context today e -> Left [ObligationActive blockers]
        | otherwise ->
            let
                locations = activeLocationsOf context e
            in
                Right
                    ( [OriginalRedacted e artifact r today locations]
                    , [LocationRemoved l r | l <- locations]
                    )


applyEvent :: RedactionState -> RedactionEvent -> RedactionState
applyEvent (RedactionState s) (OriginalRedacted _ artifact _ _ _) = RedactionState (Set.insert artifact s)
