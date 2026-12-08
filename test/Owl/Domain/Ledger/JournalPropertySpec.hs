-- | 仕訳の性質テスト（設計書 13.3 P-01, P-02）。
module Owl.Domain.Ledger.JournalPropertySpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sort)
import Test.Hspec
import Test.QuickCheck hiding (Positive, getPositive)

import Data.Map.Strict qualified as Map

import Owl.Domain.Book.Account hiding (applyEvent, decide)
import Owl.Domain.Ledger.Journal
import Owl.Domain.Shared.Money
import Support.Fixtures
import Support.LedgerFixtures


postableAccounts :: [AccountId]
postableAccounts = [bank, equipment, accumDep, payable, supplies, ownerDraw, sales]


anyLine :: Gen LineInput
anyLine =
    line
        <$> elements postableAccounts
        <*> elements [Debit, Credit]
        <*> chooseInteger (1, 10 ^ (12 :: Int))


-- | 借方合計と貸方合計が一致する明細。借方を任意に作り、同額を任意の数の貸方に分ける。
balancedLines :: Gen [LineInput]
balancedLines = do
    debits <- listOf1 (chooseInteger (1, 10 ^ (9 :: Int)))
    let
        grandTotal = sum debits
    k <- chooseInt (0, 4)
    cuts <-
        if grandTotal > 1 then nubOrd . sort <$> vectorOf k (chooseInteger (1, grandTotal - 1)) else pure []
    let
        credits = zipWith (-) (cuts <> [grandTotal]) (0 : cuts)
    dl <- mapM (\n -> (\a -> line a Debit n) <$> elements postableAccounts) debits
    cl <- mapM (\n -> (\a -> line a Credit n) <$> elements postableAccounts) credits
    shuffle (dl <> cl)


-- | 貸借一致した明細と任意の明細を半々に混ぜる（空虚な成功を防ぐ）。
mixedLines :: Gen [LineInput]
mixedLines = frequency [(1, balancedLines), (1, listOf anyLine)]


postedFrom :: [LineInput] -> Either [JournalError] LedgerState
postedFrom ls = do
    let
        l0 = given [CreateDraft (eid 1) (draft (day 2027 2 1) "p" ls)]
    evs <- decide ctx (Post (eid 1) []) l0
    pure (foldl' applyEvent l0 evs)


reversedFrom :: [LineInput] -> Either [JournalError] LedgerState
reversedFrom ls =
    postedFrom ls >>= \l -> foldl' applyEvent l <$> decide ctx (Reverse (eid 1) (eid 2) (day 2027 2 28) why) l


sides :: JournalEntry -> (Integer, Integer)
sides e = (sumSide Debit, sumSide Credit)
    where
        sumSide s = sum [minor (toMoney (lineAmount x)) | x <- journalLines e, lineSide x == s]


spec :: Spec
spec = do
    describe "P-01 INV-001 確定できた仕訳は常に貸借一致する（安全性）" $
        it "property: every successfully posted entry is balanced" $
            checkCoverage $
                forAll mixedLines $ \ls ->
                    let
                        accepted = either (const False) (const True) (postedFrom ls)
                    in
                        cover 30 accepted "accepted" $
                            cover 30 (not accepted) "rejected" $
                                case postedFrom ls of
                                    Left _ -> property True
                                    Right l -> case findEntry (eid 1) l of
                                        Nothing -> counterexample "posted entry is missing" False
                                        Just e -> entryStatus e === Posted .&&. uncurry (===) (sides e)

    describe "P-01 完全性：貸借一致した仕訳は必ず確定できる" $
        it "property: balanced lines on postable accounts in an open period always post" $
            property $
                forAll balancedLines $
                    \ls -> either (\es -> counterexample (show es) False) (const (property True)) (postedFrom ls)

    describe "P-01 不一致の仕訳は必ず拒否される" $
        it "property: lines whose totals differ are always rejected as Unbalanced" $
            property $
                forAll balancedLines $ \ls -> forAll (chooseInteger (1, 1000)) $ \extra ->
                    case postedFrom (line bank Debit extra : ls) of
                        Left es -> counterexample (show es) (any isUnbalanced es)
                        Right _ -> counterexample "accepted an unbalanced entry" False

    describe "明細の並び順に依存しない" $
        it "property: shuffling lines changes neither acceptance nor net effect" $
            property $
                forAll mixedLines $ \ls -> forAll (shuffle ls) $ \ls' ->
                    (deriveNetByAccount <$> postedFrom ls) === (deriveNetByAccount <$> postedFrom ls')
                        .||. (isLeft' (postedFrom ls) .&&. isLeft' (postedFrom ls'))

    describe "P-02 FR-COR-001 元仕訳と反対仕訳" $
        it "property: both entries survive, are linked, and net to zero for every touched account" $
            property $
                forAll balancedLines $ \ls ->
                    case reversedFrom ls of
                        Left es -> counterexample (show es) False
                        Right l -> case (findEntry (eid 1) l, findEntry (eid 2) l) of
                            (Just o, Just r) ->
                                reversedBy o === Just (eid 2)
                                    .&&. origin r === ReversalOf (eid 1) why
                                    .&&. Map.keysSet (deriveNetByAccount l)
                                        === Map.keysSet (Map.fromList [(lineAccount x, ()) | x <- journalLines o])
                                    .&&. property (all (== 0) (Map.elems (deriveNetByAccount l)))
                            _ -> counterexample "original or reversal entry is missing" False
    where
        isUnbalanced (Unbalanced _ _) = True
        isUnbalanced _ = False
        isLeft' = either (const True) (const False)
