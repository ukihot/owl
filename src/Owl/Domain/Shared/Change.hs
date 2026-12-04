-- | 会計上の変更区分（設計書 6.17.3 の軸 ②）。利用者が選び、矛盾だけを拒否する（C1〜C6）。
module Owl.Domain.Shared.Change
    ( ChangeCategory (..)
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty)
import GHC.Generics (Generic)

import Owl.Domain.Shared.Id (Id, Kind (..), PolicyRef)


data ChangeCategory
    = -- | 会計方針の変更（新しい版）
      PolicyChange PolicyRef
    | -- | 会計上の見積りの変更
      EstimateChange
    | -- | 表示方法の変更（分類・表示区分）
      PresentationChange
    | -- | 誤謬の訂正。確定した誤謬の評価を参照する
      ErrorCorrection (NonEmpty (Id 'KAssessment))
    | -- | 会計上の変更にも誤謬にも当たらない更新（概算額から確定額へ 等）
      NotAnAccountingChange
    deriving stock (Data, Eq, Generic, Show)
