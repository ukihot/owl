{- | 集約をまたぐ訂正のドメインサービス（設計書 6.9.5, J10, FR-CLR-014）。

有効な消込がある仕訳の取消は、仕訳集約だけでも消込集約だけでも判断できない。
利用者が明示したときだけ、消込の取消と仕訳の取消を一つの判断として決める。
内部では各集約の decide を再利用し、仮の状態を順に作って全体を検証し、すべて成功したときだけ全イベントを返す。
-}
module Domain.Correction
    ( CorrectionContext (..)
    , CorrectionCommand (..)
    , CorrectionEvents (..)
    , CollateralAllocation (..)
    , CorrectionError (..)
    , decideCorrection
    , postingContextFor
    , clearingContextFor
    )
where

import Data.Data (Data)
import Data.List (sortOn)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (ChartState)
import Domain.Clearing
    ( Clearing
    , ClearingCommand (..)
    , ClearingContext (..)
    , ClearingError
    , ClearingEvent (..)
    , ClearingId
    , ClearingState
    , allocatedAmount
    , allocationList
    , appliedOn
    , clearingId
    , findActiveClearingsOn
    , origination
    , resolution
    )
import Domain.Ledger.Journal
    ( EntryId
    , JournalCommand (..)
    , JournalError
    , JournalEvent
    , LedgerState
    , PostingContext (..)
    , findEntry
    , lineIds
    )
import Domain.Management (ManagementState)
import Domain.Master.Counterparty (CounterpartyState)
import Domain.Master.Office (OfficeState)
import Domain.Period.FiscalYear (PeriodLookupResult)
import Domain.Shared.Id (LineId)
import Domain.Shared.Money (minor, toMoney)
import Domain.Shared.Reason

import Domain.Clearing qualified as C
import Domain.Ledger.Journal qualified as J


-- | 訂正の判断に必要な、帳簿の変わらない情報。台帳と消込の状態は判断のたびに渡す。
data CorrectionContext = CorrectionContext {
    correctionChart :: ChartState
    , correctionPeriodOf :: Day -> PeriodLookupResult
    , correctionBookStart :: Maybe Day
    , correctionCounterparties :: CounterpartyState
    , correctionManagement :: ManagementState
    , correctionOffices :: OfficeState
    }


data CorrectionCommand
    = -- | 対象仕訳、反対仕訳の識別子、取消日、理由。仕訳に充当している有効な消込もすべて取り消す
      ReverseWithClearings EntryId EntryId Day Reason
    deriving stock (Data, Eq, Generic, Show)


-- | 消込を取り消すと一緒に外れる、対象仕訳と無関係な充当（消込は全体として取り消されるため）。
data CollateralAllocation = CollateralAllocation {
    collateralClearing :: ClearingId
    , collateralOrigination :: LineId
    , collateralResolution :: LineId
    , collateralAmount :: Integer
    }
    deriving stock (Data, Eq, Generic, Show)


data CorrectionEvents = CorrectionEvents {
    clearingEvents :: [ClearingEvent]
    , journalEvents :: [JournalEvent]
    , collateralAllocations :: [CollateralAllocation]
    }
    deriving stock (Data, Eq, Generic, Show)


data CorrectionError
    = ClearingRejected ClearingId [ClearingError]
    | JournalRejected [JournalError]
    deriving stock (Data, Eq, Generic, Show)


{- | 消込の取消と仕訳の取消を一つの判断として決める。
違反はすべて集めて返し、一つでもあればイベントを一つも返さない（全か無か）。
-}
decideCorrection
    :: CorrectionContext
    -> CorrectionCommand
    -> LedgerState
    -> ClearingState
    -> Either [CorrectionError] CorrectionEvents
decideCorrection ctx (ReverseWithClearings target new day r) ledger clearings
    | null errors = Right (CorrectionEvents cancellations reversal collateral)
    | otherwise = Left errors
    where
        targets = findActiveClearingsForEntry ledger clearings target

        -- 各消込の取消を Clearing の判断で検証する
        cancellationResults =
            [ (clearingId c, C.decide (clearingContextFor ctx ledger) (CancelClearing (clearingId c) r) clearings)
            | c <- targets
            ]
        cancellationErrors = [ClearingRejected i es | (i, Left es) <- cancellationResults]
        cancellations = concat [evs | (_, Right evs) <- cancellationResults]

        -- 消込をすべて取り消した後の仮の状態で、仕訳の取消を仕訳の判断で検証する
        afterCancellation = foldl' C.applyEvent clearings [ClearingCancelled (clearingId c) r | c <- targets]
        journalResult = J.decide (postingContextFor ctx ledger afterCancellation) (Reverse target new day r) ledger
        reversal = either (const []) id journalResult

        errors = cancellationErrors <> either (pure . JournalRejected) (const []) journalResult

        -- 対象仕訳と無関係な充当も、消込と一緒に外れる
        ownLines = maybe [] lineIds (findEntry target ledger)
        collateral =
            [ CollateralAllocation
                (clearingId c)
                (origination a)
                (resolution a)
                (minor (toMoney (allocatedAmount a)))
            | c <- targets
            , a <- allocationList c
            , origination a `notElem` ownLines
            , resolution a `notElem` ownLines
            ]


-- | 仕訳の判断に使う文脈。仕訳に充当している有効な消込を引けるようにし、単独の取消でも J10 を守る。
postingContextFor :: CorrectionContext -> LedgerState -> ClearingState -> PostingContext
postingContextFor ctx ledger clearings =
    PostingContext {
        chart = correctionChart ctx
        , findPeriodOf = correctionPeriodOf ctx
        , bookStart = correctionBookStart ctx
        , findActiveClearingsOnEntry = map clearingId . findActiveClearingsForEntry ledger clearings
        , counterparties = correctionCounterparties ctx
        , management = correctionManagement ctx
        , offices = correctionOffices ctx
        }


clearingContextFor :: CorrectionContext -> LedgerState -> ClearingContext
clearingContextFor ctx ledger =
    ClearingContext {
        chartState = correctionChart ctx
        , ledgerState = ledger
        , findPeriodOfDay = correctionPeriodOf ctx
        }


-- | 仕訳のいずれかの明細に充当している有効な消込（適用日順、重複なし）。
findActiveClearingsForEntry :: LedgerState -> ClearingState -> EntryId -> [Clearing]
findActiveClearingsForEntry ledger clearings e =
    sortOn (\c -> (appliedOn c, clearingId c)) $
        nubOrdOn
            clearingId
            [c | l <- maybe [] lineIds (findEntry e ledger), c <- findActiveClearingsOn l clearings]
    where
        nubOrdOn f = Map.elems . Map.fromList . map (\x -> (f x, x))
