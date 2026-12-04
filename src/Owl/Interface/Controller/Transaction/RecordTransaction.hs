-- | コントローラー：単純な取引の一括記録（要件 7.1）。入力欄を 'RecordTransactionRequest' に詰め替える。
module Owl.Interface.Controller.Transaction.RecordTransaction
    ( transactionFields
    , transactionRequest
    , transactionUseCase
    , factKindNames
    , treatmentNames
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Owl.Application.Command.Transaction.RecordTransaction (recordTransaction)
import Owl.Application.Port.Transaction.RecordTransaction
import Owl.Domain.Fact (FactKind (..))
import Owl.Domain.Policy (Treatment (..))
import Owl.Domain.Shared.Validation (toEither)
import Owl.Interface.Controller.Form


-- | 入力欄と初期値。今日の日付の経費を、そのまま確定する。
transactionFields :: Day -> [(Text, Text)]
transactionFields today =
    [ ("Kind", "purchase")
    , ("Date", showDay today)
    , ("Description", "")
    , ("Counterparty", "")
    , ("Amount", "")
    , ("Debit account", "")
    , ("Credit account", "")
    , ("Treatment", "expense")
    , ("Reason", "")
    , ("Why entered by hand", "")
    , ("Post", "yes")
    ]


transactionRequest :: Form -> Either [FieldError] RecordTransactionRequest
transactionRequest form =
    toEither
        ( RecordTransactionRequest
            <$> choice form "Kind" factKindNames
            <*> date form "Date"
            <*> text form "Description"
            <*> optional form "Counterparty"
            <*> amount form "Amount"
            <*> text form "Debit account"
            <*> text form "Credit account"
            <*> choice form "Treatment" treatmentNames
            <*> optional form "Reason"
            <*> text form "Why entered by hand"
            <*> pure []
            <*> choice form "Post" yesNo
        )


transactionUseCase :: Form -> Either [FieldError] (UseCase RecordTransactionResponse)
transactionUseCase form = (\r env s -> recordTransaction env s r) <$> transactionRequest form


factKindNames :: [(Text, FactKind)]
factKindNames =
    [ ("sale", Sale)
    , ("purchase", Purchase)
    , ("receipt", Receipt)
    , ("payment", Payment)
    , ("resource-acquisition", ResourceAcquisition)
    , ("resource-disposal", ResourceDisposal)
    , ("borrowing", Borrowing)
    , ("repayment", Repayment)
    , ("transfer", Transfer)
    , ("capital-contribution", CapitalContribution)
    , ("owner-contribution", OwnerContribution)
    , ("owner-drawing", OwnerDrawing)
    , ("return", Return)
    , ("refund", Refund)
    ]


treatmentNames :: [(Text, Treatment)]
treatmentNames =
    [ ("expense", Expense)
    , ("capitalize-ppe", CapitalizePPE)
    , ("recognize-payable", RecognizePayable)
    , ("recognize-receivable", RecognizeReceivable)
    , ("recognize-revenue", RecognizeRevenue)
    , ("settle-open-item", SettleOpenItem)
    , ("transfer-funds", TransferFunds)
    , ("owner-equity", OwnerEquity)
    , ("borrow", Borrow)
    , ("repay", Repay)
    , ("no-entry", NoEntry)
    , ("depreciate", Depreciate)
    , ("dispose", Dispose)
    ]
