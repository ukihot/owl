-- | 文言：入力欄の候補とマスタの参照（FR-MST-007）。
module Owl.Interface.Catalog.Master.Lookup
    ( lookupTitle
    , noMatchText
    )
where

import Data.Text (Text)

import Owl.Interface.Catalog.Language (Language (..))
import Owl.Interface.Controller.Master.Lookup (Lookup (..))


lookupTitle :: Language -> Lookup -> Text
lookupTitle = \case
    English -> \case
        PostableAccounts -> " Accounts "
        SummaryAccounts -> " Summary accounts "
        Counterparties -> " Counterparties "
        Offices -> " Offices "
    Japanese -> \case
        PostableAccounts -> " 科目 "
        SummaryAccounts -> " 集計用の科目 "
        Counterparties -> " 取引先 "
        Offices -> " 部署 "


noMatchText :: Language -> Text
noMatchText = \case
    English -> "Nothing matches."
    Japanese -> "当てはまる項目がありません。"
