-- | 仕訳集約（設計書 6.8）。
--
-- 集約ルートは 'JournalEntry'、子エンティティは 'JournalLine'。どちらも構成子を公開しない。
-- 明細を作る・変える・消す手段は、ルートの識別子を指定するコマンド
-- （'AddLine' 'EditLine' 'RemoveLine'）だけであり、検証はルートの状態に対して行う。
-- 確定済み（'Posted'）の仕訳を変更するコマンド・イベントは存在しない（J6）。
module Owl.Domain.Ledger.Journal
  ( EntryId
  , EntryKind (..)
  , EntryStatus (..)
  , Origin (..)
  , PostingKey (..)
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
  , JournalLine
  , lineNo
  , lineAccount
  , lineSide
  , lineAmount
  , lineCounterparty
  , lineDueDate
  , lineMemo
  , LineInput (..)
  , DraftInput (..)
  , Ledger
  , emptyLedger
  , lookupEntry
  , PostingContext (..)
  , JournalCommand (..)
  , JournalEvent (..)
  , JournalError (..)
  , decide
  , apply
  , netByAccount
  ) where

import Data.Foldable (traverse_)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Owl.Domain.Book.Account (AccountId, Chart, Postability (..), Side (..), postability)
import Owl.Domain.Period.FiscalYear (PeriodId, PeriodLookup (..), PeriodStatus (..))
import Owl.Domain.Shared.Id
import Owl.Domain.Shared.Money
import Owl.Domain.Shared.Reason
import Owl.Domain.Shared.Validation

type EntryId = Id 'KJournal

data EntryKind = Regular | Opening | Adjustment | Reversal
  deriving stock (Eq, Show)

data EntryStatus = Draft | Posted
  deriving stock (Eq, Show)

newtype PostingKey = PostingKey Text
  deriving stock (Eq, Ord, Show)

data Origin
  = FromDecisions (NonEmpty (Id 'KDecision))
  | Manual Reason
  | ReversalOf EntryId Reason
  | OpeningBalance
  deriving stock (Eq, Show)

data JournalLine = JournalLine
  { lineNo :: Int
  , lineAccount :: AccountId
  , lineSide :: Side
  , lineAmount :: Positive
  , lineCounterparty :: Maybe Text
  , lineDueDate :: Maybe Day
  , lineMemo :: Maybe Text
  }
  deriving stock (Eq, Show)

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
  deriving stock (Eq, Show)

data LineInput = LineInput
  { liAccount :: AccountId
  , liSide :: Side
  , liAmount :: Positive
  , liCounterparty :: Maybe Text
  , liDueDate :: Maybe Day
  , liMemo :: Maybe Text
  }
  deriving stock (Eq, Show)

data DraftInput = DraftInput
  { diKind :: EntryKind
  , diDate :: Day
  , diDescription :: Text
  , diLines :: [LineInput]
  , diOrigin :: Origin
  , diPostingKey :: Maybe PostingKey
  }
  deriving stock (Eq, Show)

newtype Ledger = Ledger (Map EntryId JournalEntry)
  deriving stock (Eq, Show)

-- | 転記の検証に必要な他コンテキストの読み取り専用の情報（設計書 4.3 規則3）。
data PostingContext = PostingContext
  { chart :: Chart
  , periodOf :: Day -> PeriodLookup
  , bookStart :: Maybe Day
  }

data JournalCommand
  = CreateDraft EntryId DraftInput
  | AddLine EntryId LineInput
  | EditLine EntryId Int LineInput
  | RemoveLine EntryId Int
  | EditHeader EntryId Day Text
  | DiscardDraft EntryId
  | Post EntryId [EntryId]
  | Reverse EntryId EntryId Day Reason
  deriving stock (Eq, Show)

data JournalEvent
  = JournalDrafted JournalEntry
  | JournalDraftEdited JournalEntry
  | JournalDraftDiscarded EntryId
  | JournalPosted EntryId
  deriving stock (Eq, Show)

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
  deriving stock (Eq, Show)

journalLines :: JournalEntry -> [JournalLine]
journalLines = Map.elems . lines_

emptyLedger :: Ledger
emptyLedger = Ledger Map.empty

lookupEntry :: EntryId -> Ledger -> Maybe JournalEntry
lookupEntry i (Ledger m) = Map.lookup i m

decide :: PostingContext -> JournalCommand -> Ledger -> Either [JournalError] [JournalEvent]
decide ctx cmd ledger@(Ledger m) = case cmd of
  CreateDraft i di ->
    toEither $
      [JournalDrafted (newEntry i di)]
        <$ ( check (not (Map.member i m)) (DuplicateEntryId i)
               *> check (diKind di /= Reversal && not (isReversalOrigin (diOrigin di))) ReversalOnlyViaReverse
               *> check ((diKind di == Opening) == (diOrigin di == OpeningBalance)) OriginKindMismatch
           )
  AddLine i li -> withDraft i $ \e ->
    Right [JournalDraftEdited e {lines_ = Map.insert (nextLineNo e) (toLine (nextLineNo e) li) (lines_ e), nextLineNo = nextLineNo e + 1}]
  EditLine i n li -> withLine i n $ \e -> [JournalDraftEdited e {lines_ = Map.insert n (toLine n li) (lines_ e)}]
  RemoveLine i n -> withLine i n $ \e -> [JournalDraftEdited e {lines_ = Map.delete n (lines_ e)}]
  EditHeader i d t -> withDraft i $ \e -> Right [JournalDraftEdited e {accountingDate = d, description = t}]
  DiscardDraft i -> withDraft i $ \_ -> Right [JournalDraftDiscarded i]
  Post i acks -> withDraft i $ \e -> toEither ([JournalPosted i] <$ postingChecks ctx ledger e acks)
  Reverse t new d r -> case Map.lookup t m of
    Nothing -> Left [EntryNotFound t]
    Just e
      | entryStatus e == Draft -> Left [NotPosted t]
      | entryKind e == Reversal -> Left [CannotReverseReversal t]
      | Just x <- reversedBy e -> Left [AlreadyReversed t x]
      | otherwise ->
          let rev = (mirror e) {entryId = new, accountingDate = d, origin = ReversalOf t r}
           in toEither $
                [JournalDrafted rev, JournalPosted new]
                  <$ ( check (not (Map.member new m)) (DuplicateEntryId new)
                         *> check (d >= accountingDate e) (ReversalBeforeOriginal (accountingDate e))
                         *> postingChecks ctx ledger rev []
                     )
  where
    -- 子（明細）への操作は、必ずルートの存在と状態を先に確認する。
    withDraft i k = case Map.lookup i m of
      Nothing -> Left [EntryNotFound i]
      Just e
        | entryStatus e /= Draft -> Left [NotDraft i]
        | otherwise -> k e
    withLine i n k = withDraft i $ \e ->
      if Map.member n (lines_ e) then Right (k e) else Left [LineNotFound i n]

isReversalOrigin :: Origin -> Bool
isReversalOrigin (ReversalOf _ _) = True
isReversalOrigin _ = False

toLine :: Int -> LineInput -> JournalLine
toLine n li = JournalLine n (liAccount li) (liSide li) (liAmount li) (liCounterparty li) (liDueDate li) (liMemo li)

newEntry :: EntryId -> DraftInput -> JournalEntry
newEntry i di =
  JournalEntry
    { entryId = i
    , entryKind = diKind di
    , accountingDate = diDate di
    , description = diDescription di
    , lines_ = Map.fromList (zip [1 ..] (zipWith toLine [1 ..] (diLines di)))
    , nextLineNo = length (diLines di) + 1
    , origin = diOrigin di
    , postingKey = diPostingKey di
    , entryStatus = Draft
    , reversedBy = Nothing
    }

-- | 全明細の貸借を反転した反対仕訳（J9）。
mirror :: JournalEntry -> JournalEntry
mirror e =
  e
    { entryKind = Reversal
    , lines_ = Map.map (\l -> l {lineSide = flipSide (lineSide l)}) (lines_ e)
    , postingKey = Nothing
    , entryStatus = Draft
    , reversedBy = Nothing
    }
  where
    flipSide Debit = Credit
    flipSide Credit = Debit

-- | 有効な確定仕訳（取り消されていない通常の仕訳）。
activePosted :: Ledger -> [JournalEntry]
activePosted (Ledger m) = [e | e <- Map.elems m, entryStatus e == Posted, reversedBy e == Nothing, entryKind e /= Reversal]

-- | 転記の検証（J1〜J5, J7, J11, FR-JNL-013）。違反はすべて集めて返す。
postingChecks :: PostingContext -> Ledger -> JournalEntry -> [EntryId] -> Validation [JournalError] ()
postingChecks ctx ledger e acks =
  check (not (null debits)) NoDebitLine
    *> check (not (null credits)) NoCreditLine
    *> check (null debits || null credits || total debits == total credits) (Unbalanced (Money JPY (total debits)) (Money JPY (total credits)))
    *> traverse_ accountCheck (journalLines e)
    *> periodCheck
    *> openingCheck
    *> keyCheck
    *> duplicateCheck
  where
    ls = journalLines e
    debits = [l | l <- ls, lineSide l == Debit]
    credits = [l | l <- ls, lineSide l == Credit]
    total xs = sum (map (minor . getPositive . lineAmount) xs)
    others = [x | x <- activePosted ledger, entryId x /= entryId e]
    accountCheck l = case postability (lineAccount l) (chart ctx) of
      Postable -> ok ()
      UnknownAccount -> failure [UnknownAccountOnLine (lineNo l) (lineAccount l)]
      IsAggregate -> failure [AggregateAccountOnLine (lineNo l) (lineAccount l)]
      IsInactive -> failure [InactiveAccountOnLine (lineNo l) (lineAccount l)]
    periodCheck = case periodOf ctx (accountingDate e) of
      NoFiscalYear -> failure [OutsideFiscalYears (accountingDate e)]
      InPeriod p Closed -> failure [PeriodClosed p]
      InPeriod _ Open -> ok ()
    openingCheck
      | entryKind e /= Opening = ok ()
      | otherwise =
          check (Just (accountingDate e) == bookStart ctx) (OpeningNotOnFirstDay (accountingDate e))
            *> traverse_ (\x -> failure [OpeningExists (entryId x)]) (take 1 [x | x <- others, entryKind x == Opening])
    keyCheck = case postingKey e of
      Nothing -> ok ()
      Just k -> traverse_ (\x -> failure [DuplicatePostingKey k (entryId x)]) (take 1 [x | x <- others, postingKey x == Just k])
    signature x = (accountingDate x, sort [(lineAccount l, lineSide l, lineAmount l) | l <- journalLines x])
    duplicateCheck = case origin e of
      Manual _ ->
        let dups = [entryId x | x <- others, signature x == signature e, entryId x `notElem` acks]
         in check (null dups) (PossibleDuplicate dups)
      _ -> ok ()

-- | 検証済みのイベントを反映する。検証はしない（設計書 4.3 規則1）。
apply :: Ledger -> JournalEvent -> Ledger
apply (Ledger m) ev = Ledger $ case ev of
  JournalDrafted e -> Map.insert (entryId e) e m
  JournalDraftEdited e -> Map.insert (entryId e) e m
  JournalDraftDiscarded i -> Map.delete i m
  JournalPosted i -> case Map.lookup i m of
    Nothing -> m
    Just e ->
      let m' = Map.insert i e {entryStatus = Posted} m
       in case origin e of
            ReversalOf t _ -> Map.adjust (\x -> x {reversedBy = Just i}) t m'
            _ -> m'

-- | 確定仕訳の科目別純増減（借方を正）。下書きは含めない（J12）。
netByAccount :: Ledger -> Map AccountId Integer
netByAccount (Ledger m) =
  Map.fromListWith (+)
    [ (lineAccount l, signed l)
    | e <- Map.elems m
    , entryStatus e == Posted
    , l <- journalLines e
    ]
  where
    signed l = let n = minor (getPositive (lineAmount l)) in if lineSide l == Debit then n else negate n
