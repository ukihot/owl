-- | 管理会計（設計書 6.24.1〜6.24.4、MG1〜MG13）のテスト。
module Domain.ManagementSpec (spec) where

import Data.List (foldl')
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromJust)
import Data.Time.Calendar (Day)
import Test.Hspec
import Test.QuickCheck hiding (reason)

import Data.Map.Strict qualified as Map

import Domain.Book.Account hiding (applyEvent, decide)
import Domain.Ledger.Journal hiding (applyEvent, decide, management, offices)
import Domain.Management
import Domain.Management.Tags
import Domain.Master.JournalTemplate (TemplateLine (..), emptyJournalTemplates)
import Domain.Master.Office (OfficeAddress (..), OfficeId, OfficeInput (..), emptyOffices)
import Domain.Shared.DateRange (DateRange, mkDateRange)
import Domain.Shared.Id (Id, Kind (..), LineId (..))
import Query.DimensionView
import Query.RecurringView
import Query.ReversalView
import Support.Fixtures
import Support.LedgerFixtures

import Domain.Book.Account qualified as Account
import Domain.Ledger.Journal qualified as Journal
import Domain.Master.Office qualified as Office


dimId :: DimensionId
dimId = mkId 700001


valA, valB :: DimensionValueId
valA = mkId 700011
valB = mkId 700012


deptRoot, deptLeaf, deptLeaf2 :: DepartmentId
deptRoot = mkId 700101
deptLeaf = mkId 700102
deptLeaf2 = mkId 700103


office1 :: OfficeId
office1 = mkId 700201


recId :: RecurringId
recId = mkId 700301


offices :: Office.OfficeState
offices =
    foldl'
        Office.applyEvent
        emptyOffices
        [ Office.OfficeRegistered
            office1
            (OfficeInput "大阪支店" (OfficeAddress Nothing ("大阪市" :| [])) (day 2026 4 1))
            True
        ]


ctxM :: LedgerState -> ManagementContext
ctxM ledger =
    ManagementContext {
        managementOffices = offices
        , managementLedger = ledger
        , managementTemplates = emptyJournalTemplates
        , managementPeriodOf = findPeriodOf ctx
        }


runM :: LedgerState -> [ManagementCommand] -> ManagementState
runM ledger = foldl' step emptyManagement
    where
        step state cmd =
            either
                (error . ("management fixture rejected: " <>) . show)
                (foldl' applyEvent state)
                (decide (ctxM ledger) cmd state)


baseCommands :: [ManagementCommand]
baseCommands =
    [ RegisterDimension dimId "製品"
    , AddDimensionValue dimId (DimensionValue valA "A" "製品A" (day 2026 4 1) Nothing)
    , AddDimensionValue dimId (DimensionValue valB "B" "製品B" (day 2027 4 1) Nothing)
    , RegisterDepartment deptRoot (DepartmentInput "HQ" "営業本部" (day 2026 4 1))
    , RegisterDepartment deptLeaf (DepartmentInput "D1" "第一営業部" (day 2026 4 1))
    , RegisterDepartment deptLeaf2 (DepartmentInput "D2" "第二営業部" (day 2026 4 1))
    , AdoptHierarchyVersion
        (day 2026 4 1)
        [(deptRoot, Nothing), (deptLeaf, Just deptRoot), (deptLeaf2, Just deptRoot)]
        why
    ]


baseState :: ManagementState
baseState = runM emptyLedger baseCommands


tagsA :: LineTags
tagsA = LineTags (Just office1) (Just deptLeaf) (Map.singleton dimId valA)


taggedLine :: AccountId -> Side -> Integer -> LineTags -> LineInput
taggedLine a s n t = (line a s n) {liTags = t}


postedTagged :: LedgerState
postedTagged =
    givenWith
        (ctxWithManagement baseState offices stdChart)
        [ CreateDraft
            (eid 1)
            ( draft
                (day 2027 2 10)
                "売上"
                [taggedLine bank Debit 1000 tagsA, taggedLine sales Credit 1000 tagsA]
            )
        , Post (eid 1) []
        , CreateDraft
            (eid 2)
            (draft (day 2027 2 11) "未割当" [line bank Debit 500, line sales Credit 500])
        , Post (eid 2) []
        ]


range2027 :: DateRange
range2027 = fromJust (mkDateRange (day 2027 1 1) (day 2027 12 31))


spec :: Spec
spec = do
    describe "MG1 分析軸の集計" $ do
        it "MG1 軸ごとの合計（未割当含む）は勘定科目の残高に等しい" $ do
            let
                view = dimensionView baseState postedTagged range2027 (CustomAxis dimId)
            dvReconciles view `shouldBe` True
            dvTotal view `shouldBe` dvLedgerTotal view
            dvRows view
                `shouldContain` [(CustomKey dimId valA, 0, [LineId (eid 1) 1, LineId (eid 1) 2])]
            -- 借方正の符号付き合計：売上科目だけ見ると -1500
            let
                salesView =
                    dimensionViewForAccount baseState postedTagged range2027 (CustomAxis dimId) sales
            dvTotal salesView `shouldBe` (-1500)
            map (\(k, n, _) -> (k, n)) (dvRows salesView)
                `shouldMatchList` [(CustomKey dimId valA, -1000), (UnassignedKey, -500)]

        it "MG1 性質：割当のある明細とない明細を混ぜても合計が一致する" $
            property $
                forAll (choose (1, 100000 :: Integer)) $ \n ->
                    forAll (choose (1, 100000 :: Integer)) $ \m ->
                        cover 50 (n > m) "tagged larger" $
                            let
                                ledger =
                                    givenWith
                                        (ctxWithManagement baseState offices stdChart)
                                        [ CreateDraft
                                            (eid 1)
                                            ( draft
                                                (day 2027 2 10)
                                                "a"
                                                [ taggedLine bank Debit n tagsA
                                                , taggedLine sales Credit n tagsA
                                                ]
                                            )
                                        , Post (eid 1) []
                                        , CreateDraft
                                            (eid 2)
                                            (draft (day 2027 2 11) "b" [line bank Debit m, line sales Credit m])
                                        , Post (eid 2) []
                                        ]
                                view =
                                    dimensionViewForAccount
                                        baseState
                                        ledger
                                        range2027
                                        DepartmentAxis
                                        sales
                            in
                                dvReconciles view && dvTotal view == negate (n + m)

    describe "MG2 必須の軸" $ do
        it "MG2 Required の軸が欠けた明細は転記できない" $ do
            let
                chart =
                    either
                        (error . show)
                        (Account.applyEvent stdChart)
                        ( Account.decide
                            (const (AccountUsage True False))
                            (SetAxisRequirement sales (CustomAxis dimId) AxisRequired why)
                            stdChart
                        )
                ledger =
                    givenWith
                        (ctxWithManagement baseState offices chart)
                        [ CreateDraft
                            (eid 1)
                            (draft (day 2027 2 10) "x" [line bank Debit 100, line sales Credit 100])
                        ]
            Journal.decide
                (ctxWithManagement baseState offices chart)
                (Post (eid 1) [])
                ledger
                `shouldRejectWith` RequiredAxisMissing 2 (CustomAxis dimId)

        it "MG2 NotUsed の軸に割り当てた明細は転記できない" $ do
            let
                chart =
                    either
                        (error . show)
                        (Account.applyEvent stdChart)
                        ( Account.decide
                            (const (AccountUsage True False))
                            (SetAxisRequirement sales DepartmentAxis AxisNotUsed why)
                            stdChart
                        )
                ledger =
                    givenWith
                        (ctxWithManagement baseState offices chart)
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 2 10)
                                "x"
                                [line bank Debit 100, taggedLine sales Credit 100 tagsA]
                            )
                        ]
            Journal.decide
                (ctxWithManagement baseState offices chart)
                (Post (eid 1) [])
                ledger
                `shouldRejectWith` AxisNotUsedOnLine 2 DepartmentAxis

    describe "MG3 値の有効期間と停止" $ do
        it "MG3 会計日に有効でない値は転記できない（境界日は有効）" $ do
            let
                earlyTags = tagsA {tagCustom = Map.singleton dimId valB}
                ledger =
                    givenWith
                        (ctxWithManagement baseState offices stdChart)
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 3 31)
                                "x"
                                [ taggedLine bank Debit 100 earlyTags
                                , taggedLine sales Credit 100 earlyTags
                                ]
                            )
                        ]
            Journal.decide (ctxWithManagement baseState offices stdChart) (Post (eid 1) []) ledger
                `shouldRejectWith` DimensionValueUnavailable 1 dimId valB
            -- validFrom 当日は有効
            let
                ok =
                    givenWith
                        (ctxWithManagement baseState offices stdChart)
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 4 1)
                                "x"
                                [ taggedLine bank Debit 100 earlyTags
                                , taggedLine sales Credit 100 earlyTags
                                ]
                            )
                        , Post (eid 1) []
                        ]
            length (findPostedEntries ok) `shouldBe` 1

        it "MG3 使用停止した軸の値は新規転記に使えないが過去の割当は解決できる" $ do
            let
                stopped = runM postedTagged (baseCommands <> [DeactivateDimension dimId why])
                view = dimensionViewForAccount stopped postedTagged range2027 (CustomAxis dimId) sales
            dvReconciles view `shouldBe` True
            map (\(k, n, _) -> (k, n)) (dvRows view)
                `shouldContain` [(CustomKey dimId valA, -1000)]

    describe "MG4 割当の変更" $ do
        it "MG4 再分類は金額・科目を変えず、変更前と理由を残す" $ do
            let
                newTags = tagsA {tagDepartment = Just deptLeaf2}
                state' =
                    either
                        (error . show)
                        (foldl' applyEvent baseState)
                        ( decide
                            (ctxM postedTagged)
                            (ReassignLineTags (eid 1) 2 newTags (reason "付替え"))
                            baseState
                        )
                view = dimensionViewForAccount state' postedTagged range2027 DepartmentAxis sales
            map (\(k, n, _) -> (k, n)) (dvRows view)
                `shouldContain` [(DepartmentKey deptLeaf2, -1000)]
            dvLedgerTotal view `shouldBe` (-1500)
            case dvHistory view of
                [h] -> do
                    tagBefore h `shouldBe` tagsA
                    tagAfter h `shouldBe` newTags
                other -> expectationFailure ("history: " <> show other)

        it "MG4 下書き・存在しない明細の再分類は拒否する" $ do
            decide (ctxM postedTagged) (ReassignLineTags (eid 99) 1 tagsA why) baseState
                `shouldSatisfy` isLeft'
            decide (ctxM postedTagged) (ReassignLineTags (eid 1) 99 tagsA why) baseState
                `shouldSatisfy` isLeft'

    describe "MG5 財務報告への不干渉" $ do
        it "MG5 割当の有無で科目残高は変わらない" $ do
            deriveNetByAccount postedTagged
                `shouldBe` Map.fromList [(bank, 1500), (sales, -1500)]

    describe "MG6〜MG8 部門階層" $ do
        it "MG6 循環する階層は拒否する" $ do
            decide
                (ctxM emptyLedger)
                ( AdoptHierarchyVersion
                    (day 2027 4 1)
                    [(deptRoot, Just deptLeaf), (deptLeaf, Just deptRoot)]
                    why
                )
                baseState
                `shouldSatisfy` isLeft'

        it "MG6 未登録の部門・重複を含む階層は拒否する" $ do
            decide
                (ctxM emptyLedger)
                (AdoptHierarchyVersion (day 2027 4 1) [(mkId 799999, Nothing)] why)
                baseState
                `shouldSatisfy` isLeft'
            decide
                (ctxM emptyLedger)
                ( AdoptHierarchyVersion
                    (day 2027 4 1)
                    [(deptLeaf, Just deptRoot), (deptLeaf, Nothing)]
                    why
                )
                baseState
                `shouldSatisfy` isLeft'

        it "MG7 末端でない部門への割当は転記できない" $ do
            let
                rootTags = tagsA {tagDepartment = Just deptRoot}
                ledger =
                    givenWith
                        (ctxWithManagement baseState offices stdChart)
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 2 10)
                                "x"
                                [ taggedLine bank Debit 100 rootTags
                                , taggedLine sales Credit 100 rootTags
                                ]
                            )
                        ]
            Journal.decide (ctxWithManagement baseState offices stdChart) (Post (eid 1) []) ledger
                `shouldRejectWith` DepartmentUnavailableOnLine 1 deptRoot

        it "MG8 上位部門は配下の合計で、全部門＋未割当は残高に一致する" $ do
            let
                view =
                    departmentRollupView baseState postedTagged range2027 HierarchyAsOfDate sales
            deptReconciles view `shouldBe` True
            deptRollupRows view `shouldContain` [(Just deptRoot, -1000)]
            deptRollupRows view `shouldContain` [(Nothing, -500)]

        it "MG8 現在の階層で組み替えた集計は版を明示する" $ do
            let
                state' =
                    runM
                        postedTagged
                        ( baseCommands
                            <> [ AdoptHierarchyVersion
                                    (day 2027 4 1)
                                    [(deptRoot, Nothing), (deptLeaf, Nothing), (deptLeaf2, Just deptRoot)]
                                    why
                               ]
                        )
                restated =
                    departmentRollupView
                        state'
                        postedTagged
                        range2027
                        (HierarchyRestated (day 2027 4 1))
                        sales
            deptRestated restated `shouldBe` Just (day 2027 4 1)
            deptRollupRows restated `shouldContain` [(Just deptRoot, 0)]

        it "拠点×部門の組合せ集計も残高に一致する" $ do
            let
                rows = officeDepartmentView baseState postedTagged range2027 sales
            sum (map snd rows) `shouldBe` (-1500)
            rows `shouldContain` [((Just office1, Just deptLeaf), -1000)]

    describe "MG9・MG10 定期取引" $ do
        let
            rentInput =
                RecurringInput {
                    riDescription = "家賃"
                    , riTemplate =
                        Right
                            ( TemplateLine supplies Nothing Nothing Debit (Just (pos 100000))
                                :| [TemplateLine bank Nothing Nothing Credit (Just (pos 100000))]
                            )
                    , riSchedule = Monthly EndOfMonth
                    , riAmounts = []
                    , riStartsOn = day 2027 1 1
                    , riEndsOn = Just (day 2027 12 31)
                    }
            rentState =
                runM emptyLedger (baseCommands <> [RegisterRecurring recId rentInput])
            rent = fromJust (findRecurring recId rentState)

        it "発生回は月末に寄せ、存在しない日はその月の末日になる" $ do
            map occurrenceDay (occurrences rent (fromJust (mkDateRange (day 2027 1 1) (day 2027 3 31))))
                `shouldBe` [day 2027 1 31, day 2027 2 28, day 2027 3 31]
            let
                day31 =
                    rentInput {riSchedule = Monthly (MonthDay 31)}
                state31 = runM emptyLedger [RegisterRecurring recId day31]
                rec31 = fromJust (findRecurring recId state31)
            map occurrenceDay (occurrences rec31 (fromJust (mkDateRange (day 2027 2 1) (day 2027 2 28))))
                `shouldBe` [day 2027 2 28]

        it "MG9 発生回の下書きは確定せず、同じ発生回の二重の下書き・確定を防ぐ" $ do
            let
                occ = Occurrence recId (day 2027 2 28)
                drafted =
                    either
                        (error . show)
                        id
                        (draftRecurrence (ctxM emptyLedger) (eid 10) occ rentState)
                ledger1 = Journal.applyEvent emptyLedger drafted
            case drafted of
                JournalDrafted e -> do
                    entryStatus e `shouldBe` Draft
                    origin e `shouldBe` FromRecurrence occ
                other -> expectationFailure (show other)
            -- 既に下書きがある発生回はもう作らない
            draftRecurrence (ctxM ledger1) (eid 11) occ rentState `shouldSatisfy` isLeft'
            -- 転記後も作らない（転記キーでも防ぐ）
            let
                ledger2 =
                    foldl'
                        Journal.applyEvent
                        ledger1
                        ( either
                            (error . show)
                            id
                            ( Journal.decide
                                (ctxWithManagement rentState offices stdChart)
                                (Post (eid 10) [])
                                ledger1
                            )
                        )
            draftRecurrence (ctxM ledger2) (eid 12) occ rentState `shouldSatisfy` isLeft'

        it "金額の履歴は適用開始日以降の発生回に効く" $ do
            let
                state' =
                    either
                        (error . show)
                        (foldl' applyEvent rentState)
                        ( decide
                            (ctxM emptyLedger)
                            ( ChangeRecurringAmount
                                recId
                                (day 2027 4 1)
                                [(1, pos 110000), (2, pos 110000)]
                                why
                            )
                            rentState
                        )
                drafted =
                    either
                        (error . show)
                        id
                        ( draftRecurrence
                            (ctxM emptyLedger)
                            (eid 20)
                            (Occurrence recId (day 2027 4 30))
                            state'
                        )
            case drafted of
                JournalDrafted e -> debitTotal e `shouldBe` 110000
                other -> expectationFailure (show other)

        it "MG10 定期取引の停止は確定済み仕訳を変えず、新しい下書きを作らない" $ do
            let
                stopped =
                    either
                        (error . show)
                        (foldl' applyEvent rentState)
                        (decide (ctxM postedTagged) (StopRecurring recId why) rentState)
            draftRecurrence (ctxM emptyLedger) (eid 30) (Occurrence recId (day 2027 3 31)) stopped
                `shouldSatisfy` isLeft'
            deriveNetByAccount postedTagged `shouldBe` Map.fromList [(bank, 1500), (sales, -1500)]

        it "未処理の発生回を一覧でき、証憑未確認を示す" $ do
            let
                views = recurringView (day 2027 3 15) rentState emptyLedger
                unprocessed =
                    [ occurrenceDay (rovOccurrence v)
                    | v <- views
                    , rovStatus v == Unprocessed
                    ]
            unprocessed `shouldBe` [day 2027 1 31, day 2027 2 28]
            all rovEvidenceMissing views `shouldBe` True

        it "不正な定期取引（開始>終了・空の明細番号・重複ID）は拒否する" $ do
            decide
                (ctxM emptyLedger)
                (RegisterRecurring recId rentInput {riEndsOn = Just (day 2026 12 31)})
                emptyManagement
                `shouldSatisfy` isLeft'
            decide (ctxM emptyLedger) (RegisterRecurring recId rentInput) rentState
                `shouldSatisfy` isLeft'

    describe "MG11〜MG13 逆仕訳の予定" $ do
        let
            accrual =
                ( draft
                    (day 2027 3 31)
                    "未払費用の見越"
                    [line supplies Debit 30000, line payable Credit 30000]
                ) {
                    diReversal = Just (ReversalPlan (day 2027 4 1))
                    }
            ledgerAccrual =
                givenWith
                    (ctxWithManagement baseState offices stdChart)
                    [CreateDraft (eid 40) accrual, Post (eid 40) []]

        it "MG12 取崩しの下書きは全明細の貸借を反転し、会計日は reverseOn、確定しない" $ do
            let
                drafted =
                    either
                        (error . show)
                        id
                        ( draftScheduledReversal
                            (ctxM ledgerAccrual)
                            (eid 41)
                            (eid 40)
                            (day 2027 4 1)
                            baseState
                        )
            case drafted of
                JournalDrafted e -> do
                    entryStatus e `shouldBe` Draft
                    accountingDate e `shouldBe` day 2027 4 1
                    origin e `shouldBe` ScheduledReversalOf (eid 40)
                    map (\l -> (lineAccount l, lineSide l)) (journalLines e)
                        `shouldBe` [(supplies, Credit), (payable, Debit)]
                other -> expectationFailure (show other)

        it "MG11 同じ仕訳の取崩しは二重に作らない（下書き・確定のどちらでも）" $ do
            let
                drafted =
                    either
                        (error . show)
                        id
                        ( draftScheduledReversal
                            (ctxM ledgerAccrual)
                            (eid 41)
                            (eid 40)
                            (day 2027 4 1)
                            baseState
                        )
                ledger1 = Journal.applyEvent ledgerAccrual drafted
            draftScheduledReversal (ctxM ledger1) (eid 42) (eid 40) (day 2027 4 2) baseState
                `shouldSatisfy` isLeft'

        it "到来前・予定のない仕訳の取崩しは作らない" $ do
            draftScheduledReversal (ctxM ledgerAccrual) (eid 41) (eid 40) (day 2027 3 31) baseState
                `shouldSatisfy` isLeft'
            draftScheduledReversal (ctxM postedTagged) (eid 41) (eid 1) (day 2027 4 1) baseState
                `shouldSatisfy` isLeft'

        it "MG13 取りやめた予定は取崩しを作らず、状態が Withdrawn になる" $ do
            let
                withdrawn =
                    foldl'
                        applyEvent
                        baseState
                        (reversalWithdrawalsFor ledgerAccrual baseState [eid 40] (reason "取消のため"))
            draftScheduledReversal (ctxM ledgerAccrual) (eid 41) (eid 40) (day 2027 4 1) withdrawn
                `shouldSatisfy` isLeft'
            map rpvStatus (reversalView (day 2027 4 2) withdrawn ledgerAccrual)
                `shouldBe` [WithdrawnPlan]

        it "予定の状態と未処理（期首を過ぎて未確定）を示す" $ do
            let
                views = reversalView (day 2027 4 2) baseState ledgerAccrual
            map (\v -> (rpvStatus v, rpvOverdue v)) views `shouldBe` [(Planned, True)]


isLeft' :: Either a b -> Bool
isLeft' (Left _) = True
isLeft' (Right _) = False
