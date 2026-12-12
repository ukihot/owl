{- | 期限の一覧（設計書 6.27, FR-DLN-003）。

帳簿の状態（納税者の属性・契約台帳）と期限の規則から、
期間内の期限を根拠付きで導出する。規則は入力であり、
法令の期限日をここに書かない。
-}
module Query.DeadlineView
    ( upcomingDeadlines
    )
where

import Data.Time.Calendar (Day)

import Domain.Book.State (BookState, bookContracts, bookTaxpayer)
import Domain.Contract (findAllContracts)
import Domain.Deadline (Deadline, DeadlineRule, deriveDeadlines)
import Domain.Taxpayer (currentProfiles, findTaxpayer)


-- | 期間 [from, until] の期限を期限日の順に返す。
upcomingDeadlines :: Day -> Day -> [DeadlineRule] -> BookState -> [Deadline]
upcomingDeadlines from until rules state =
    deriveDeadlines from until rules profiles contracts
    where
        profiles = maybe [] currentProfiles (findTaxpayer (bookTaxpayer state))
        contracts = findAllContracts (bookContracts state)
