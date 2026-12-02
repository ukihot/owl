-- | 仕訳集約（設計書 6.8）。集約ルートを経由しない子エンティティ（明細）の更新は存在しない。
module Owl.Domain.Ledger.JournalSpec (spec) where

import Test.Hspec

import Data.Map.Strict qualified as Map

import Owl.Domain.Book.Account hiding (applyEvent, decide)
import Owl.Domain.Ledger.Journal
import Owl.Domain.Period.FiscalYear (PeriodId (..))
import Support.Fixtures
import Support.LedgerFixtures


-- | 仕訳を取り出す。存在しなければ理由を示して失敗する（部分関数を使わない）。
expectEntry :: EntryId -> LedgerState -> IO JournalEntry
expectEntry i l = maybe (fail ("journal entry not found: " <> show i)) pure (findEntry i l)


lineNos :: JournalEntry -> [Int]
lineNos = map lineNo . journalLines


spec :: Spec
spec = do
    describe "CreateDraft 正常系" $ do
        it "creates a draft whose lines are numbered from 1" $ do
            e <- expectEntry (eid 1) (given [CreateDraft (eid 1) purchase])
            entryStatus e `shouldBe` Draft
            lineNos e `shouldBe` [1, 2]
            map lineAccount (journalLines e) `shouldBe` [equipment, payable]
        it "3.5 a draft may be unbalanced and empty (drafts are freely editable)" $ do
            shouldAccept (whenRun emptyLedger (CreateDraft (eid 1) (draft (day 2027 2 1) "空" [])))
            shouldAccept
                (whenRun emptyLedger (CreateDraft (eid 1) (draft (day 2027 2 1) "不一致" [line bank Debit 1])))
        it "a draft may reference an aggregate or unknown account (checked at posting)" $
            shouldAccept
                ( whenRun
                    emptyLedger
                    (CreateDraft (eid 1) (draft (day 2027 2 1) "x" [line sgaGroup Debit 1, line (aid 777) Credit 1]))
                )

    describe "CreateDraft 異常系" $ do
        it "rejects a duplicate entry id" $
            whenRun (given [CreateDraft (eid 1) purchase]) (CreateDraft (eid 1) purchase)
                `shouldRejectWith` DuplicateEntryId (eid 1)
        it "rejects a duplicate id even after the original was posted" $
            whenRun (given (posted (eid 1) purchase)) (CreateDraft (eid 1) purchase)
                `shouldRejectWith` DuplicateEntryId (eid 1)
        it "J8 rejects creating a Reversal-kind entry directly" $
            whenRun emptyLedger (CreateDraft (eid 1) purchase {diKind = Reversal})
                `shouldRejectWith` ReversalOnlyViaReverse
        it "J8 rejects a ReversalOf origin given directly" $
            whenRun emptyLedger (CreateDraft (eid 1) purchase {diOrigin = ReversalOf (eid 9) why})
                `shouldRejectWith` ReversalOnlyViaReverse
        it "J11 rejects an Opening entry without OpeningBalance origin" $
            whenRun emptyLedger (CreateDraft (eid 1) purchase {diKind = Opening})
                `shouldRejectWith` OriginKindMismatch
        it "J11 rejects an OpeningBalance origin on a regular entry" $
            whenRun emptyLedger (CreateDraft (eid 1) purchase {diOrigin = OpeningBalance})
                `shouldRejectWith` OriginKindMismatch

    describe "子エンティティ（明細）は集約ルート経由でのみ更新できる" $ do
        let
            l0 = given [CreateDraft (eid 1) purchase]
        it "AddLine appends with the next line number" $ do
            e <- expectEntry (eid 1) (given [CreateDraft (eid 1) purchase, AddLine (eid 1) (line bank Debit 5)])
            lineNos e `shouldBe` [1, 2, 3]
        it "EditLine replaces only the addressed line" $ do
            e <-
                expectEntry
                    (eid 1)
                    (given [CreateDraft (eid 1) purchase, EditLine (eid 1) 2 (line payable Credit 999)])
            map lineAmount (journalLines e) `shouldBe` [pos 1000000, pos 999]
            lineNos e `shouldBe` [1, 2]
        it "RemoveLine removes only the addressed line" $
            (lineNos <$> findEntry (eid 1) (given [CreateDraft (eid 1) purchase, RemoveLine (eid 1) 1]))
                `shouldBe` Just ([2])
        it "FR-JNL-012 a removed line number is never reused" $
            ( lineNos
                <$> findEntry
                    (eid 1)
                    ( given
                        [CreateDraft (eid 1) purchase, RemoveLine (eid 1) 2, AddLine (eid 1) (line payable Credit 1000000)]
                    )
            )
                `shouldBe` Just ([1, 3])
        it "EditHeader changes date and description of a draft" $ do
            e <-
                expectEntry (eid 1) (given [CreateDraft (eid 1) purchase, EditHeader (eid 1) (day 2027 3 1) "修正"])
            (accountingDate e, description e) `shouldBe` (day 2027 3 1, "修正")
        it "rejects AddLine to an unknown entry" $
            whenRun l0 (AddLine (eid 2) (line bank Debit 1)) `shouldRejectWith` EntryNotFound (eid 2)
        it "rejects EditLine of a missing line" $
            whenRun l0 (EditLine (eid 1) 9 (line bank Debit 1)) `shouldRejectWith` LineNotFound (eid 1) 9
        it "rejects RemoveLine of a missing line" $
            whenRun l0 (RemoveLine (eid 1) 9) `shouldRejectWith` LineNotFound (eid 1) 9
        it "rejects addressing a line through another entry" $ do
            let
                l =
                    given
                        [ CreateDraft (eid 1) purchase
                        , CreateDraft (eid 2) (draft (day 2027 2 1) "one line" [line bank Debit 1])
                        ]
            whenRun l (EditLine (eid 2) 2 (line bank Debit 1)) `shouldRejectWith` LineNotFound (eid 2) 2
        it "rejects line numbers below 1" $
            whenRun l0 (EditLine (eid 1) 0 (line bank Debit 1)) `shouldRejectWith` LineNotFound (eid 1) 0
        it "discarding the root removes its lines with it (no orphan findChildren)" $ do
            let
                l = given [CreateDraft (eid 1) purchase, DiscardDraft (eid 1)]
            findEntry (eid 1) l `shouldBe` Nothing
            whenRun l (EditLine (eid 1) 1 (line bank Debit 1)) `shouldRejectWith` EntryNotFound (eid 1)
            whenRun l (AddLine (eid 1) (line bank Debit 1)) `shouldRejectWith` EntryNotFound (eid 1)
        it "rejects discarding an unknown entry" $
            whenRun emptyLedger (DiscardDraft (eid 1)) `shouldRejectWith` EntryNotFound (eid 1)

    describe "J6 FR-JNL-011 確定仕訳はどのコマンドでも変更・削除できない" $ do
        let
            l = given (posted (eid 1) purchase)
            mutations =
                [ ("AddLine", AddLine (eid 1) (line bank Debit 1))
                , ("EditLine", EditLine (eid 1) 1 (line bank Debit 1))
                , ("RemoveLine", RemoveLine (eid 1) 1)
                , ("EditHeader", EditHeader (eid 1) (day 2027 3 1) "改ざん")
                , ("DiscardDraft", DiscardDraft (eid 1))
                , ("Post", Post (eid 1) [])
                ]
        mapM_
            ( \(n, cmd) -> it ("rejects " <> n <> " on a posted entry") $ whenRun l cmd `shouldRejectWith` NotDraft (eid 1)
            )
            mutations
        it
            "also rejects a line number that does not exist on a posted entry as NotDraft (root checked first)"
            $ whenRun l (EditLine (eid 1) 9 (line bank Debit 1)) `shouldRejectWith` NotDraft (eid 1)
        it "the reversal entry itself is posted and immutable" $
            whenRun
                (given (posted (eid 1) purchase <> [Reverse (eid 1) (eid 2) (day 2027 2 20) why]))
                (EditLine (eid 2) 1 (line bank Debit 1))
                `shouldRejectWith` NotDraft (eid 2)

    describe "Post 正常系" $ do
        it "emits JournalPosted and the entry becomes Posted" $ do
            whenRun (given [CreateDraft (eid 1) purchase]) (Post (eid 1) [])
                `shouldBe` Right [JournalPosted (eid 1)]
            (entryStatus <$> findEntry (eid 1) (given (posted (eid 1) purchase))) `shouldBe` Just (Posted)
        it "accepts a compound entry (FR-JNL-002)" $
            shouldAccept $
                whenRun
                    ( given
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 2 1)
                                "複合"
                                [line supplies Debit 300, line equipment Debit 700, line bank Credit 400, line payable Credit 600]
                            )
                        ]
                    )
                    (Post (eid 1) [])
        it "FR-BOOK-004 J11 posts an Opening entry on the book's first day" $ do
            let
                o =
                    (draft (day 2027 1 1) "期首" [line bank Debit 5, line ownerDraw Credit 5])
                        { diKind = Opening
                        , diOrigin = OpeningBalance
                        }
            decide ctxOpen (Post (eid 1) []) (givenWith ctxOpen [CreateDraft (eid 1) o])
                `shouldBe` Right [JournalPosted (eid 1)]

    describe "Post 異常系（J1〜J5, J7, J11）" $ do
        let
            try ls = whenRun (given [CreateDraft (eid 1) (draft (day 2027 2 1) "x" ls)]) (Post (eid 1) [])
        it "rejects an unknown entry" $
            whenRun emptyLedger (Post (eid 1) []) `shouldRejectWith` EntryNotFound (eid 1)
        it "J2 rejects an entry without lines" $ try [] `shouldBe` Left [NoDebitLine, NoCreditLine]
        it "J2 rejects an entry without credit" $ try [line bank Debit 1] `shouldRejectWith` NoCreditLine
        it "J2 rejects an entry without debit" $ try [line bank Credit 1] `shouldRejectWith` NoDebitLine
        it "J1 AC-003 rejects an unbalanced entry with both totals" $
            try [line equipment Debit 1000000, line payable Credit 900000]
                `shouldRejectWith` Unbalanced (yen 1000000) (yen 900000)
        it "J1 rejects off-by-one imbalance" $
            try [line bank Debit 1, line sales Credit 2] `shouldRejectWith` Unbalanced (yen 1) (yen 2)
        it "J4 AC-004 rejects an unknown account" $
            try [line (aid 777) Debit 1, line sales Credit 1]
                `shouldRejectWith` UnknownAccountOnLine 1 (aid 777)
        it "J4 A3 rejects an aggregate account" $
            try [line sgaGroup Debit 1, line sales Credit 1]
                `shouldRejectWith` AggregateAccountOnLine 1 sgaGroup
        it "J4 rejects an inactive account" $ do
            let
                c = chartFrom (standardChart <> [DeactivateAccount supplies why])
                l =
                    givenWith
                        (ctxWith c)
                        [CreateDraft (eid 1) (draft (day 2027 2 1) "x" [line supplies Debit 1, line bank Credit 1])]
            decide (ctxWith c) (Post (eid 1) []) l `shouldRejectWith` InactiveAccountOnLine 1 supplies
        it "J5 AC-046 rejects a date in a closed period" $
            whenRun (given [CreateDraft (eid 1) purchase {diDate = day 2027 1 31}]) (Post (eid 1) [])
                `shouldRejectWith` PeriodClosed (PeriodId "2027-01")
        it "J5 rejects a date outside every fiscal year" $
            whenRun (given [CreateDraft (eid 1) purchase {diDate = day 2028 1 1}]) (Post (eid 1) [])
                `shouldRejectWith` OutsideFiscalYears (day 2028 1 1)
        it "3.5 reports every violation at once" $
            whenRun
                (given [CreateDraft (eid 1) (draft (day 2027 1 15) "x" [line sgaGroup Debit 2, line sales Credit 1])])
                (Post (eid 1) [])
                `shouldBe` Left
                    [Unbalanced (yen 2) (yen 1), AggregateAccountOnLine 1 sgaGroup, PeriodClosed (PeriodId "2027-01")]
        it "J7 rejects a duplicate posting key" $ do
            let
                d = fromDecision 1 "dec:1:1" purchase
            whenRun (given (posted (eid 1) d <> [CreateDraft (eid 2) d])) (Post (eid 2) [])
                `shouldRejectWith` DuplicatePostingKey (PostingKey "dec:1:1") (eid 1)
        it "J7 allows the same posting key once the original is reversed" $ do
            let
                d = fromDecision 1 "dec:1:1" purchase
            shouldAccept
                ( whenRun
                    (given (posted (eid 1) d <> [Reverse (eid 1) (eid 2) (day 2027 2 20) why, CreateDraft (eid 3) d]))
                    (Post (eid 3) [])
                )
        it "different posting keys with identical lines are not duplicates" $
            shouldAccept
                ( whenRun
                    ( given
                        ( posted (eid 1) (fromDecision 1 "dec:1:1" purchase)
                            <> [CreateDraft (eid 2) (fromDecision 2 "dec:2:1" purchase)]
                        )
                    )
                    (Post (eid 2) [])
                )
        it "FR-JNL-013 rejects a manual entry identical to a posted one" $
            whenRun (given (posted (eid 1) purchase <> [CreateDraft (eid 2) purchase])) (Post (eid 2) [])
                `shouldRejectWith` PossibleDuplicate [eid 1]
        it "FR-JNL-013 accepts it when the duplicate is acknowledged" $
            shouldAccept
                (whenRun (given (posted (eid 1) purchase <> [CreateDraft (eid 2) purchase])) (Post (eid 2) [eid 1]))
        it "a reversed entry is not a duplicate candidate" $
            shouldAccept
                ( whenRun
                    ( given
                        ( posted (eid 1) purchase
                            <> [Reverse (eid 1) (eid 2) (day 2027 2 20) why, CreateDraft (eid 3) purchase]
                        )
                    )
                    (Post (eid 3) [])
                )
        it "same lines on a different date are not duplicates" $
            shouldAccept
                ( whenRun
                    (given (posted (eid 1) purchase <> [CreateDraft (eid 2) purchase {diDate = day 2027 2 11}]))
                    (Post (eid 2) [])
                )
        it "J11 rejects an Opening entry not on the book's first day" $
            whenRun
                ( given
                    [ CreateDraft
                        (eid 1)
                        (draft (day 2027 2 1) "期首" [line bank Debit 5, line ownerDraw Credit 5])
                            { diKind = Opening
                            , diOrigin = OpeningBalance
                            }
                    ]
                )
                (Post (eid 1) [])
                `shouldRejectWith` OpeningNotOnFirstDay (day 2027 2 1)
        it "J11 rejects a second active Opening entry" $ do
            let
                o =
                    (draft (day 2027 1 1) "期首" [line bank Debit 5, line ownerDraw Credit 5])
                        { diKind = Opening
                        , diOrigin = OpeningBalance
                        }
                l = givenWith ctxOpen (posted (eid 1) o <> [CreateDraft (eid 2) o])
            decide ctxOpen (Post (eid 2) [eid 1]) l `shouldRejectWith` OpeningExists (eid 1)

    describe "Reverse 正常系（FR-COR-001, J9）" $ do
        let
            l = given (posted (eid 1) purchase)
        it "posts a mirrored reversal entry linked to the original" $
            case whenRun l (Reverse (eid 1) (eid 2) (day 2027 2 20) why) of
                Right [JournalDrafted r, JournalPosted i] -> do
                    i `shouldBe` eid 2
                    entryKind r `shouldBe` Reversal
                    origin r `shouldBe` ReversalOf (eid 1) why
                    map (\x -> (lineAccount x, lineSide x, lineAmount x)) (journalLines r)
                        `shouldBe` [(equipment, Credit, pos 1000000), (payable, Debit, pos 1000000)]
                other -> expectationFailure (show other)
        it "marks the original as reversed by the new entry" $
            ( reversedBy
                <$> findEntry (eid 1) (given (posted (eid 1) purchase <> [Reverse (eid 1) (eid 2) (day 2027 2 20) why]))
            )
                `shouldBe` Just (Just (eid 2))
        it "P-02 AC-032 the net effect of original and reversal is zero" $
            deriveNetByAccount
                (given (posted (eid 1) purchase <> [Reverse (eid 1) (eid 2) (day 2027 2 20) why]))
                `shouldBe` Map.fromList [(equipment, 0), (payable, 0)]

    describe "反対仕訳の不変条件（取消の経緯を失わない）" $ do
        let
            before' = given (posted (eid 1) purchase)
            after' = given (posted (eid 1) purchase <> [Reverse (eid 1) (eid 2) (day 2027 2 20) (reason "誤った科目")])
        it "Original Preservation: the original's content is unchanged except the reversal link" $ do
            o0 <- expectEntry (eid 1) before'
            o1 <- expectEntry (eid 1) after'
            (journalLines o1, accountingDate o1, description o1, origin o1, entryStatus o1, postingKey o1)
                `shouldBe` (journalLines o0, accountingDate o0, description o0, origin o0, entryStatus o0, postingKey o0)
        it "Reversal Existence: the reversal entry exists and is posted" $
            entryStatus <$> findEntry (eid 2) after' `shouldBe` Just Posted
        it "Reversal Relationship: original points to reversal and reversal points to original" $ do
            (reversedBy <$> findEntry (eid 1) after') `shouldBe` Just (Just (eid 2))
            (origin <$> findEntry (eid 2) after') `shouldBe` Just (ReversalOf (eid 1) (reason "誤った科目"))
        it "Reversal Rationale: the reason is kept on the reversal" $
            (origin <$> findEntry (eid 2) after') `shouldBe` Just (ReversalOf (eid 1) (reason "誤った科目"))
        it
            "Reversal Accuracy: every line is mirrored with the same account, amount, counterparty and due date"
            $ do
                o <- expectEntry (eid 1) after'
                r <- expectEntry (eid 2) after'
                let
                    strip x = (lineNo x, lineAccount x, lineAmount x, lineCounterparty x, lineDueDate x, lineMemo x)
                map strip (journalLines r) `shouldBe` map strip (journalLines o)
                map lineSide (journalLines r)
                    `shouldBe` map (\x -> if lineSide x == Debit then Credit else Debit) (journalLines o)
        it "Reversal Accuracy: the reversal carries the requested date, not the original's" $
            (accountingDate <$> findEntry (eid 2) after') `shouldBe` Just (day 2027 2 20)
        it "Single Reversal: the original's reversal link is never overwritten" $
            whenRun after' (Reverse (eid 1) (eid 3) (day 2027 2 21) why)
                `shouldRejectWith` AlreadyReversed (eid 1) (eid 2)
        it "reversal does not inherit the original's posting key (no key collision)" $
            ( postingKey
                <$> findEntry
                    (eid 2)
                    ( given
                        (posted (eid 1) (fromDecision 1 "dec:1:1" purchase) <> [Reverse (eid 1) (eid 2) (day 2027 2 20) why])
                    )
            )
                `shouldBe` Just (Nothing)

    describe "Reverse 異常系（J5, J8, FR-COR-006）" $ do
        let
            l = given (posted (eid 1) purchase)
        it "rejects an unknown target" $
            whenRun l (Reverse (eid 9) (eid 2) (day 2027 2 20) why) `shouldRejectWith` EntryNotFound (eid 9)
        it "rejects reversing a draft" $
            whenRun (given [CreateDraft (eid 1) purchase]) (Reverse (eid 1) (eid 2) (day 2027 2 20) why)
                `shouldRejectWith` NotPosted (eid 1)
        it "FR-COR-006 rejects a double reversal" $
            whenRun
                (given (posted (eid 1) purchase <> [Reverse (eid 1) (eid 2) (day 2027 2 20) why]))
                (Reverse (eid 1) (eid 3) (day 2027 2 21) why)
                `shouldRejectWith` AlreadyReversed (eid 1) (eid 2)
        it "J8 rejects reversing a reversal" $
            whenRun
                (given (posted (eid 1) purchase <> [Reverse (eid 1) (eid 2) (day 2027 2 20) why]))
                (Reverse (eid 2) (eid 3) (day 2027 2 21) why)
                `shouldRejectWith` CannotReverseReversal (eid 2)
        it "J5 FR-COR-009 rejects a reversal dated in a closed period" $
            whenRun l (Reverse (eid 1) (eid 2) (day 2027 1 31) why)
                `shouldRejectWith` PeriodClosed (PeriodId "2027-01")
        it "rejects a reversal dated outside every fiscal year" $
            whenRun l (Reverse (eid 1) (eid 2) (day 2028 1 5) why)
                `shouldRejectWith` OutsideFiscalYears (day 2028 1 5)
        it "rejects a reversal dated before the original" $
            whenRun l (Reverse (eid 1) (eid 2) (day 2027 2 9) why)
                `shouldRejectWith` ReversalBeforeOriginal (day 2027 2 10)
        it "rejects a reversal id that already exists" $
            whenRun
                (given (posted (eid 1) purchase <> [CreateDraft (eid 2) purchase]))
                (Reverse (eid 1) (eid 2) (day 2027 2 20) why)
                `shouldRejectWith` DuplicateEntryId (eid 2)

    describe "deriveNetByAccount（確定仕訳だけを集計。下書きは含めない：J12）" $ do
        it "sums posted lines as debit minus credit" $
            deriveNetByAccount (given (posted (eid 1) purchase))
                `shouldBe` Map.fromList [(equipment, 1000000), (payable, -1000000)]
        it "ignores drafts" $ deriveNetByAccount (given [CreateDraft (eid 1) purchase]) `shouldBe` Map.empty
