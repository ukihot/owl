{- | 未消込明細（設計書 6.9.1）。書き込み側が消込の検証に使う値。

確定済みで有効な仕訳明細から導出し、保存しない。ここには検証に必要な事実（科目・種類・当初金額・日付）だけを置く。
残額・決済状態・決済の経緯の説明は読み取り側（"Owl.Query.OpenItemView"）の責務である（設計書 4.4）。
-}
module Owl.Domain.Clearing.OpenItem
    ( OpenItemKind (..)
    , OpenItem
    , itemLine
    , itemAccount
    , itemKind
    , originalAmount
    , itemDate
    , findOpenItem
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Owl.Domain.Book.Account (AccountId, ChartState, deriveNormalSide, findAccount, openItem)
import Owl.Domain.Clearing.Clearing
import Owl.Domain.Ledger.JournalEntry
    ( LedgerState
    , accountingDate
    , findLineById
    , isActive
    , lineAccount
    , lineAmount
    , lineSide
    )
import Owl.Domain.Shared.Id (LineId)
import Owl.Domain.Shared.Money


data OpenItem = OpenItem
    { itemLine :: LineId
    , itemAccount :: AccountId
    , itemKind :: OpenItemKind
    , originalAmount :: Positive
    , itemDate :: Day
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 消込の対象になる明細か。確定済みで取り消されていない仕訳の、未消込管理科目の明細だけが対象（FR-OPN-001）。
科目の通常残高側の明細が発生側、反対側が解消側。
-}
findOpenItem :: ChartState -> LedgerState -> LineId -> Maybe OpenItem
findOpenItem chart ledger l = do
    (e, ln) <- findLineById l ledger
    account <- findAccount (lineAccount ln) chart
    if isActive e && openItem account
        then
            Just
                OpenItem
                    { itemLine = l
                    , itemAccount = lineAccount ln
                    , itemKind = if lineSide ln == deriveNormalSide account then Origination else Resolution
                    , originalAmount = lineAmount ln
                    , itemDate = accountingDate e
                    }
        else Nothing
