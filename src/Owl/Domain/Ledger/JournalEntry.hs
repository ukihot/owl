{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE PatternSynonyms #-}

{- | 仕訳エンティティと台帳（設計書 6.8.1〜6.8.5）。

集約ルートは 'JournalEntry'、子エンティティは 'JournalLine'。どちらも構成子を公開しない。
明細を作る・変える・消すのはルートのメソッド（'addLine' 'editLine' 'removeLine'）だけで、
各メソッドはまずルートが下書きであることを確かめる。
自分の状態だけで判断できる規則（貸借一致・反対仕訳の生成など）はエンティティが持ち、
科目表・会計期間・他の仕訳を読む必要がある規則は "Owl.Domain.Ledger.PostingService" が持つ。
-}
module Owl.Domain.Ledger.JournalEntry
    ( -- * 識別子と値
      EntryId
    , LineId (..)
    , EntryKind (..)
    , EntryStatus (..)
    , Origin (..)
    , PostingKey (..)
    , LineInput (..)
    , DraftInput (..)
    , JournalError (..)

      -- * 子エンティティ
    , JournalLine
    , lineNo
    , lineAccount
    , lineSubaccount
    , lineSide
    , lineAmount
    , lineCounterparty
    , lineDueDate
    , lineMemo
    , lineResource

      -- * 集約ルート
    , JournalEntry
    , entryId
    , entryKind
    , accountingDate
    , description
    , journalLines
    , origin
    , postingKey
    , entryStatus
    , reversedBy
    , lineIds
    , findLine

      -- ** 振る舞い
    , createDraftEntry
    , addLine
    , editLine
    , removeLine
    , editHeader
    , validateDraft
    , debitTotal
    , creditTotal
    , validateBalance
    , isActive
    , hasSameEffect
    , netEffect
    , reverseEntry
    , createAmendment
    , validateAmendable

      -- * 台帳（集約の集合）
    , LedgerState
    , emptyLedger
    , findEntry
    , findLineById
    , findActiveEntries
    , findPostedEntries
    , signedAmount
    , findDraftEntries
    , deriveNetByAccount
    , activeAdjustments
    , correctionGroup
    , correctedBy
    , JournalEvent (..)
    , applyEvent
    )
where

import Data.Data (Data)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Owl.Domain.Book.Account (AccountId, Side (..), SubaccountId, opposite)
import Owl.Domain.Counterparty (CounterpartyId, CounterpartyProblem)
import Owl.Domain.Period.FiscalYear (PeriodId)
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money
import Owl.Domain.Shared.Reason


type EntryId = Id 'KJournal


data EntryKind = Regular | Opening | ClosingAdjustment | Reversal
    deriving stock (Data, Eq, Generic, Show)


data EntryStatus = Draft | Posted
    deriving stock (Data, Eq, Generic, Show)


newtype PostingKey = PostingKey Text
    deriving stock (Data, Eq, Generic, Ord, Show)


data Origin
    = FromDecisions (NonEmpty (Id 'KDecision))
    | Manual Reason
    | ReversalOf EntryId Reason
    | -- | 訂正：グループ全体を取り消して正しい仕訳を記録する（K2）。対象はグループの根
      CorrectionOf EntryId Reason (NonEmpty (Id 'KDecision))
    | -- | 差額修正：元の仕訳を残し差額だけを記録する（K5）。対象はグループの根
      AdjustmentOf EntryId (NonEmpty (Id 'KDecision))
    | OpeningBalance
    deriving stock (Data, Eq, Generic, Show)


data LineInput = LineInput
    { liAccount :: AccountId
    , liSubaccount :: Maybe SubaccountId
    , liSide :: Side
    , liAmount :: Positive
    , liCounterparty :: Maybe CounterpartyId
    , liDueDate :: Maybe Day
    , liMemo :: Maybe Text
    , liResource :: Maybe (Id 'KResource)
    }
    deriving stock (Data, Eq, Generic, Show)


data DraftInput = DraftInput
    { diKind :: EntryKind
    , diDate :: Day
    , diDescription :: Text
    , diLines :: [LineInput]
    , diOrigin :: Origin
    , diPostingKey :: Maybe PostingKey
    }
    deriving stock (Data, Eq, Generic, Show)


data JournalError
    = EntryNotFound EntryId
    | DuplicateEntryId EntryId
    | NotDraft EntryId
    | LineNotFound EntryId Int
    | ReversalOnlyViaReverse
    | OriginKindMismatch
    | NoDebitLine
    | NoCreditLine
    | Unbalanced Money Money
    | UnknownAccountOnLine Int AccountId
    | AggregateAccountOnLine Int AccountId
    | InactiveAccountOnLine Int AccountId
    | -- | 明細の補助科目が明細の勘定科目に属さない（未登録を含む。A9）。
      SubaccountAccountMismatch Int SubaccountId AccountId
    | InactiveSubaccountOnLine Int SubaccountId
    | RequiredSubaccountMissing Int AccountId
    | -- | 新しい転記の明細の取引先が使えない（MS4・J13）。
      CounterpartyUnavailableOnLine Int CounterpartyId CounterpartyProblem
    | OutsideFiscalYears Day
    | PeriodClosed PeriodId
    | DuplicatePostingKey PostingKey EntryId
    | PossibleDuplicate [EntryId]
    | OpeningNotOnFirstDay Day
    | OpeningExists EntryId
    | NotPosted EntryId
    | AlreadyReversed EntryId EntryId
    | CannotReverseReversal EntryId
    | ReversalBeforeOriginal Day
    | HasActiveClearings EntryId [Id 'KClearing]
    | HasActiveAdjustments EntryId [EntryId]
    | CannotAmendAdjustment EntryId
    | AmendmentBeforeOriginal Day
    | AmendmentOnlyViaCommand
    | CorrectionGroupMismatch [EntryId]
    | NoEffectiveChange
    deriving stock (Data, Eq, Generic, Show)


-- 子エンティティ ------------------------------------------------------------

data JournalLine
    = JournalLine
        Int
        AccountId
        (Maybe SubaccountId)
        Side
        Positive
        (Maybe CounterpartyId)
        (Maybe Day)
        (Maybe Text)
        (Maybe (Id 'KResource))
    deriving stock (Data, Eq, Generic, Show)


-- | 公開するアクセサは読み取り専用。明細の編集は仕訳の下書きを経由する。
pattern LineView
    :: Int
    -> AccountId
    -> Maybe SubaccountId
    -> Side
    -> Positive
    -> Maybe CounterpartyId
    -> Maybe Day
    -> Maybe Text
    -> Maybe (Id 'KResource)
    -> JournalLine
pattern LineView
    { lineNo
    , lineAccount
    , lineSubaccount
    , lineSide
    , lineAmount
    , lineCounterparty
    , lineDueDate
    , lineMemo
    , lineResource
    } <-
    JournalLine
        lineNo
        lineAccount
        lineSubaccount
        lineSide
        lineAmount
        lineCounterparty
        lineDueDate
        lineMemo
        lineResource


{-# COMPLETE LineView #-}


toLine :: Int -> LineInput -> JournalLine
toLine n li =
    JournalLine
        n
        (liAccount li)
        (liSubaccount li)
        (liSide li)
        (liAmount li)
        (liCounterparty li)
        (liDueDate li)
        (liMemo li)
        (liResource li)


-- 集約ルート ----------------------------------------------------------------

data JournalEntry = JournalEntry
    { entryId :: EntryId
    , entryKind :: EntryKind
    , accountingDate :: Day
    , description :: Text
    , lines_ :: Map Int JournalLine
    , nextLineNo :: Int
    , origin :: Origin
    , postingKey :: Maybe PostingKey
    , entryStatus :: EntryStatus
    , reversedBy :: Maybe EntryId
    }
    deriving stock (Data, Eq, Generic, Show)


journalLines :: JournalEntry -> [JournalLine]
journalLines = Map.elems . lines_


lineIds :: JournalEntry -> [LineId]
lineIds e = [LineId (entryId e) (lineNo l) | l <- journalLines e]


findLine :: Int -> JournalEntry -> Maybe JournalLine
findLine n = Map.lookup n . lines_


-- | 下書きを作る。種類と由来の整合はエンティティ自身が保証する（J8, J11）。
createDraftEntry :: EntryId -> DraftInput -> Either [JournalError] JournalEntry
createDraftEntry i di = case diOrigin di of
    (CorrectionOf {}; AdjustmentOf {}) -> Left [AmendmentOnlyViaCommand]
    _ -> draftEntry i di


{- | 訂正・差額修正の仕訳を作る（K2, K5）。由来が訂正・差額修正であることは呼び出し側（'Correct'・'Adjust'）が確かめる。
転記はコマンドが同じ判断の中で行う。
-}
createAmendment :: EntryId -> DraftInput -> Either [JournalError] JournalEntry
createAmendment = draftEntry


draftEntry :: EntryId -> DraftInput -> Either [JournalError] JournalEntry
draftEntry i di
    | diKind di == Reversal || isReversalOrigin (diOrigin di) = Left [ReversalOnlyViaReverse]
    | (diKind di == Opening) /= (diOrigin di == OpeningBalance) = Left [OriginKindMismatch]
    | otherwise =
        Right
            JournalEntry
                { entryId = i
                , entryKind = diKind di
                , accountingDate = diDate di
                , description = diDescription di
                , lines_ = Map.fromList [(n, toLine n li) | (n, li) <- zip [1 ..] (diLines di)]
                , nextLineNo = length (diLines di) + 1
                , origin = diOrigin di
                , postingKey = diPostingKey di
                , entryStatus = Draft
                , reversedBy = Nothing
                }
    where
        isReversalOrigin (ReversalOf _ _) = True
        isReversalOrigin _ = False


-- | 下書きでなければ拒否する。子への操作はすべてこれを通る（J6）。
validateDraft :: JournalEntry -> Either [JournalError] JournalEntry
validateDraft e
    | entryStatus e == Draft = Right e
    | otherwise = Left [NotDraft (entryId e)]


-- | 明細番号は再利用しない（FR-JNL-012）。
addLine :: LineInput -> JournalEntry -> Either [JournalError] JournalEntry
addLine li e = do
    d <- validateDraft e
    pure
        d
            { lines_ = Map.insert (nextLineNo d) (toLine (nextLineNo d) li) (lines_ d)
            , nextLineNo = nextLineNo d + 1
            }


editLine :: Int -> LineInput -> JournalEntry -> Either [JournalError] JournalEntry
editLine n li e = do
    d <- existingLine n e
    pure d {lines_ = Map.insert n (toLine n li) (lines_ d)}


removeLine :: Int -> JournalEntry -> Either [JournalError] JournalEntry
removeLine n e = do
    d <- existingLine n e
    pure d {lines_ = Map.delete n (lines_ d)}


editHeader :: Day -> Text -> JournalEntry -> Either [JournalError] JournalEntry
editHeader day text e = do
    d <- validateDraft e
    pure d {accountingDate = day, description = text}


existingLine :: Int -> JournalEntry -> Either [JournalError] JournalEntry
existingLine n e = do
    d <- validateDraft e
    if Map.member n (lines_ d) then Right d else Left [LineNotFound (entryId d) n]


debitTotal, creditTotal :: JournalEntry -> Integer
debitTotal = sideTotal Debit
creditTotal = sideTotal Credit


sideTotal :: Side -> JournalEntry -> Integer
sideTotal s e = sum [minor (toMoney (lineAmount l)) | l <- journalLines e, lineSide l == s]


-- | 仕訳が自分自身について満たすべき規則の違反（J1, J2）。
validateBalance :: JournalEntry -> [JournalError]
validateBalance e =
    [NoDebitLine | noDebit]
        <> [NoCreditLine | noCredit]
        <> [ Unbalanced (Money JPY (debitTotal e)) (Money JPY (creditTotal e))
           | not noDebit
           , not noCredit
           , debitTotal e /= creditTotal e
           ]
    where
        noDebit = not (any ((== Debit) . lineSide) (journalLines e))
        noCredit = not (any ((== Credit) . lineSide) (journalLines e))


-- | 会計上の効果を持つ確定仕訳か（取り消されておらず、反対仕訳でもない）。
isActive :: JournalEntry -> Bool
isActive e = entryStatus e == Posted && reversedBy e == Nothing && entryKind e /= Reversal


-- | 会計日と明細（科目・補助科目・取引先・貸借・金額）の組が同じか。手動仕訳の重複検出に使う（FR-JNL-013）。
hasSameEffect :: JournalEntry -> JournalEntry -> Bool
hasSameEffect a b = signature a == signature b
    where
        signature x =
            ( accountingDate x
            , sort
                [ (lineAccount l, lineSubaccount l, lineCounterparty l, lineSide l, lineAmount l)
                | l <- journalLines x
                ]
            )


-- | 訂正・差額修正の対象にできるか（K1, K3, K6）。対象は確定済みで取り消されていないグループの根。
validateAmendable :: JournalEntry -> Either [JournalError] JournalEntry
validateAmendable e
    | entryStatus e /= Posted = Left [NotPosted (entryId e)]
    | entryKind e == Reversal = Left [CannotReverseReversal (entryId e)]
    | Just x <- reversedBy e = Left [AlreadyReversed (entryId e) x]
    | AdjustmentOf _ _ <- origin e = Left [CannotAmendAdjustment (entryId e)]
    | otherwise = Right e


{- | 仕訳の集まりの正味の効果。科目・補助科目・取引先・期日・資源ごとの借方を正とした合計で、零は除く（K8）。
摘要・メモ・会計日は効果に含めない。
-}
netEffect
    :: [JournalEntry]
    -> Map (AccountId, Maybe SubaccountId, Maybe CounterpartyId, Maybe Day, Maybe (Id 'KResource)) Integer
netEffect entries =
    Map.filter (/= 0) $
        Map.fromListWith
            (+)
            [ ( (lineAccount l, lineSubaccount l, lineCounterparty l, lineDueDate l, lineResource l)
              , signedAmount l
              )
            | e <- entries
            , l <- journalLines e
            ]


signedAmount :: JournalLine -> Integer
signedAmount l = let n = minor (toMoney (lineAmount l)) in if lineSide l == Debit then n else negate n


{- | この仕訳を取り消す反対仕訳を作る（FR-COR-001, J8, J9）。
日付が元仕訳より前でないことは、2 つの仕訳の関係なので転記時に PostingService が確かめる。
明細番号・科目・補助科目・金額・取引先・期日・メモを保ったまま貸借だけを反転する。
-}
reverseEntry :: EntryId -> Day -> Reason -> JournalEntry -> Either [JournalError] JournalEntry
reverseEntry new day r e
    | entryStatus e /= Posted = Left [NotPosted (entryId e)]
    | entryKind e == Reversal = Left [CannotReverseReversal (entryId e)]
    | Just x <- reversedBy e = Left [AlreadyReversed (entryId e) x]
    | otherwise =
        Right
            e
                { entryId = new
                , entryKind = Reversal
                , accountingDate = day
                , lines_ = Map.map reverseLine (lines_ e)
                , origin = ReversalOf (entryId e) r
                , postingKey = Nothing
                , entryStatus = Draft
                , reversedBy = Nothing
                }
    where
        reverseLine (LineView n account subaccount side amount counterparty due memo resource) =
            JournalLine n account subaccount (opposite side) amount counterparty due memo resource


-- 台帳 ----------------------------------------------------------------------

newtype LedgerState = LedgerState (Map EntryId JournalEntry)
    deriving stock (Data, Eq, Generic, Show)


emptyLedger :: LedgerState
emptyLedger = LedgerState Map.empty


findEntry :: EntryId -> LedgerState -> Maybe JournalEntry
findEntry i (LedgerState m) = Map.lookup i m


findLineById :: LineId -> LedgerState -> Maybe (JournalEntry, JournalLine)
findLineById (LineId i n) l = do
    e <- findEntry i l
    ln <- findLine n e
    pure (e, ln)


findActiveEntries :: LedgerState -> [JournalEntry]
findActiveEntries (LedgerState m) = filter isActive (Map.elems m)


findPostedEntries :: LedgerState -> [JournalEntry]
findPostedEntries (LedgerState m) = filter ((== Posted) . entryStatus) (Map.elems m)


findDraftEntries :: LedgerState -> [JournalEntry]
findDraftEntries (LedgerState m) = filter ((== Draft) . entryStatus) (Map.elems m)


-- | 確定仕訳の科目別純増減（借方を正）。下書きは含めない（J12）。
deriveNetByAccount :: LedgerState -> Map AccountId Integer
deriveNetByAccount (LedgerState m) =
    Map.fromListWith
        (+)
        [(lineAccount l, signedAmount l) | e <- Map.elems m, entryStatus e == Posted, l <- journalLines e]


data JournalEvent
    = JournalDrafted JournalEntry
    | JournalDraftEdited JournalEntry
    | JournalDraftDiscarded EntryId
    | JournalPosted EntryId
    deriving stock (Data, Eq, Generic, Show)


-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
applyEvent :: LedgerState -> JournalEvent -> LedgerState
applyEvent (LedgerState m) ev = LedgerState $ case ev of
    JournalDrafted e -> Map.insert (entryId e) e m
    JournalDraftEdited e -> Map.insert (entryId e) e m
    JournalDraftDiscarded i -> Map.delete i m
    JournalPosted i -> case Map.lookup i m of
        Nothing -> m
        Just e ->
            let
                m' = Map.insert i e {entryStatus = Posted} m
            in
                case origin e of
                    ReversalOf t _ -> Map.adjust (\x -> x {reversedBy = Just i}) t m'
                    _ -> m'


-- | 根に対する有効な差額修正（確定済み・未取消。識別子順）。
activeAdjustments :: EntryId -> LedgerState -> [EntryId]
activeAdjustments root (LedgerState m) =
    [ entryId e
    | e <- Map.elems m
    , isActive e
    , AdjustmentOf target _ <- [origin e]
    , target == root
    ]


-- | 訂正で取り消す仕訳：根と、その有効な差額修正（K2）。
correctionGroup :: EntryId -> LedgerState -> [EntryId]
correctionGroup root ledger = root : activeAdjustments root ledger


-- | 根を訂正した仕訳 N（導出。K3）。
correctedBy :: EntryId -> LedgerState -> Maybe EntryId
correctedBy root (LedgerState m) =
    case [ entryId e
         | e <- Map.elems m
         , entryStatus e == Posted
         , CorrectionOf target _ _ <- [origin e]
         , target == root
         ] of
        i : _ -> Just i
        [] -> Nothing
