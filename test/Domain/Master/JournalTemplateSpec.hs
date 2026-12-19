-- | 仕訳辞書（設計書 6.23.4、MS8、FR-MST-005）。
module Domain.Master.JournalTemplateSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Test.Hspec hiding (after)

import Domain.Book.Account (AccountCommand (..), ChartState, Side (..), SubaccountRequirement (..))
import Domain.Master.Counterparty (CounterpartyCommand (..), CounterpartyId, CounterpartyProblem (..))
import Domain.Master.JournalTemplate
import Domain.Ledger.JournalEntry (DraftInput (..), EntryKind (..), LineInput (..), Origin (..))
import Domain.Management.Tags (emptyLineTags)
import Domain.Shared.Money (Currency (..), Money (..))
import Support.Fixtures

import Domain.Book.Account qualified as Account
import Domain.Master.Counterparty qualified as Counterparty


tid :: Int -> JournalTemplateId
tid = mkId


supplier :: CounterpartyId
supplier = mkId 7001


bankSub :: Account.SubaccountId
bankSub = mkId 9001


chart :: ChartState
chart =
    chartFrom
        ( standardChart
            <> [AddSubaccount bank bankSub "01" "みずほ銀行"]
        )


ctx :: JournalTemplateContext
ctx =
    JournalTemplateContext
        chart
        (counterpartiesFrom [RegisterCounterparty supplier supplierInput])


-- | 消耗品費（借方・金額は記帳時）／普通預金（貸方・補助科目と取引先つき）。
input :: JournalTemplateInput
input =
    JournalTemplateInput
        "消耗品の購入"
        ["消耗品", "shomohin"]
        "消耗品の購入"
        ( TemplateLine supplies Nothing (Just supplier) Debit Nothing
            :| [TemplateLine bank (Just bankSub) Nothing Credit Nothing]
        )


fixedInput :: JournalTemplateInput
fixedInput =
    input {
        jtLines =
            TemplateLine supplies Nothing Nothing Debit (Just (pos 3000))
                :| [TemplateLine bank Nothing Nothing Credit (Just (pos 3000))]
        }


templatesAfter :: [JournalTemplateCommand] -> Either [JournalTemplateError] JournalTemplateState
templatesAfter = go emptyJournalTemplates
    where
        go state [] = Right state
        go state (c : cs) = decide ctx c state >>= \events -> go (foldl' applyEvent state events) cs


after
    :: [JournalTemplateCommand]
    -> JournalTemplateCommand
    -> Either [JournalTemplateError] [JournalTemplateEvent]
after setup command = templatesAfter setup >>= decide ctx command


registered :: [JournalTemplateCommand]
registered = [RegisterJournalTemplate (tid 1) input]


deactivated :: [JournalTemplateCommand]
deactivated = registered <> [DeactivateJournalTemplate (tid 1) (reason "使わない")]


templateOf :: [JournalTemplateCommand] -> Either [JournalTemplateError] (Maybe JournalTemplate)
templateOf setup = findJournalTemplate (tid 1) <$> templatesAfter setup


expand
    :: [JournalTemplateCommand]
    -> [(Int, Integer)]
    -> Either [JournalTemplateError] (Either [JournalTemplateError] DraftInput)
expand setup amounts = do
    found <- templateOf setup
    pure $ case found of
        Nothing -> Left [JournalTemplateNotFound (tid 1)]
        Just template ->
            expandTemplate ctx (day 2027 4 5) Nothing [(n, pos a) | (n, a) <- amounts] why template


spec :: Spec
spec = do
    describe "RegisterJournalTemplate（FR-MST-005）" $ do
        it "登録した辞書は有効で、名称・検索語・摘要・明細を保持する" $ do
            fmap (fmap journalTemplateContent) (templateOf registered) `shouldBe` Right (Just input)
            fmap (fmap isActive) (templateOf registered) `shouldBe` Right (Just True)
        it "金額を固定した明細も登録できる" $
            after [] (RegisterJournalTemplate (tid 1) fixedInput)
                `shouldBe` Right [JournalTemplateRegistered (tid 1) fixedInput]
        it "同じ ID の二重登録を拒否する" $
            after registered (RegisterJournalTemplate (tid 1) input)
                `shouldRejectWith` DuplicateJournalTemplateId (tid 1)
        it "空の名称・空の摘要をまとめて拒否する" $
            after [] (RegisterJournalTemplate (tid 1) input {jtName = " ", jtDescription = ""})
                `shouldBe` Left [BlankJournalTemplateName, BlankJournalTemplateDescription]
        it "空の検索語を拒否する" $
            after [] (RegisterJournalTemplate (tid 1) input {jtSearchTerms = ["消耗品", " "]})
                `shouldRejectWith` BlankSearchTerm
        it "検索語の重複（大小・前後の空白を除いて同じ）を拒否する" $
            after [] (RegisterJournalTemplate (tid 1) input {jtSearchTerms = ["Rent", " rent "]})
                `shouldRejectWith` DuplicateSearchTerm "rent"
        it "借方だけ・貸方だけの型を拒否する" $ do
            after
                []
                ( RegisterJournalTemplate
                    (tid 1)
                    input {jtLines = TemplateLine supplies Nothing Nothing Debit Nothing :| []}
                )
                `shouldRejectWith` NoCreditTemplateLine
            after
                []
                ( RegisterJournalTemplate
                    (tid 1)
                    input {jtLines = TemplateLine bank Nothing Nothing Credit Nothing :| []}
                )
                `shouldRejectWith` NoDebitTemplateLine
        it "全明細の金額が固定で貸借が合わない型を拒否する" $
            after
                []
                ( RegisterJournalTemplate
                    (tid 1)
                    fixedInput {
                        jtLines =
                            TemplateLine supplies Nothing Nothing Debit (Just (pos 3000))
                                :| [TemplateLine bank Nothing Nothing Credit (Just (pos 2000))]
                        }
                )
                `shouldRejectWith` UnbalancedTemplate (Money JPY 3000) (yen 2000)
        it "一部の金額が空欄なら、固定分だけでは貸借を判定しない" $
            after
                []
                ( RegisterJournalTemplate
                    (tid 1)
                    input {
                        jtLines =
                            TemplateLine supplies Nothing Nothing Debit (Just (pos 3000))
                                :| [TemplateLine bank Nothing Nothing Credit Nothing]
                        }
                )
                `shouldSatisfy` isRight'

    describe "明細の参照の検証（MS4）" $ do
        it "存在しない科目を拒否する" $
            after
                []
                ( RegisterJournalTemplate
                    (tid 1)
                    input {jtLines = TemplateLine (aid 424242) Nothing Nothing Debit Nothing :| creditLine}
                )
                `shouldRejectWith` UnknownAccountOnTemplateLine 1 (aid 424242)
        it "集計用の科目を拒否する" $
            after
                []
                ( RegisterJournalTemplate
                    (tid 1)
                    input {jtLines = TemplateLine sgaGroup Nothing Nothing Debit Nothing :| creditLine}
                )
                `shouldRejectWith` AggregateAccountOnTemplateLine 1 sgaGroup
        it "使用を停止した科目を拒否する" $ do
            let
                stopped =
                    JournalTemplateContext
                        ( chartFrom
                            (standardChart <> [AddSubaccount bank bankSub "01" "みずほ銀行", DeactivateAccount supplies why])
                        )
                        (templateCounterparties ctx)
            decide stopped (RegisterJournalTemplate (tid 1) input) emptyJournalTemplates
                `shouldRejectWith` InactiveAccountOnTemplateLine 1 supplies
        it "他の科目の補助科目を拒否する" $
            after
                []
                ( RegisterJournalTemplate
                    (tid 1)
                    input {
                        jtLines =
                            TemplateLine supplies (Just bankSub) Nothing Debit Nothing :| creditLine
                        }
                )
                `shouldRejectWith` SubaccountMismatchOnTemplateLine 1 bankSub supplies
        it "存在しない補助科目を拒否する" $
            after
                []
                ( RegisterJournalTemplate
                    (tid 1)
                    input {
                        jtLines =
                            TemplateLine bank (Just (mkId 9999)) Nothing Debit Nothing :| creditLine
                        }
                )
                `shouldRejectWith` SubaccountMismatchOnTemplateLine 1 (mkId 9999) bank
        it "使用を停止した補助科目を拒否する" $ do
            let
                stopped =
                    JournalTemplateContext
                        ( chartFrom
                            ( standardChart
                                <> [ AddSubaccount bank bankSub "01" "みずほ銀行"
                                   , DeactivateSubaccount bank bankSub why
                                   ]
                            )
                        )
                        (templateCounterparties ctx)
            decide stopped (RegisterJournalTemplate (tid 1) input) emptyJournalTemplates
                `shouldRejectWith` InactiveSubaccountOnTemplateLine 2 bankSub
        it "補助科目が必須の科目で補助科目のない明細を拒否する" $ do
            let
                required =
                    JournalTemplateContext
                        ( chartFrom
                            ( standardChart
                                <> [ AddSubaccount bank bankSub "01" "みずほ銀行"
                                   , SetSubaccountRequirement bank Required why
                                   ]
                            )
                        )
                        (templateCounterparties ctx)
                noSub =
                    input {
                        jtLines =
                            TemplateLine supplies Nothing Nothing Debit Nothing
                                :| [TemplateLine bank Nothing Nothing Credit Nothing]
                        }
            decide required (RegisterJournalTemplate (tid 1) noSub) emptyJournalTemplates
                `shouldRejectWith` RequiredSubaccountMissingOnTemplateLine 2 bank
        it "存在しない取引先・使用を停止した取引先を拒否する" $ do
            after
                []
                ( RegisterJournalTemplate
                    (tid 1)
                    input {
                        jtLines =
                            TemplateLine supplies Nothing (Just (mkId 7002)) Debit Nothing :| creditLine
                        }
                )
                `shouldRejectWith` CounterpartyUnavailableOnTemplateLine
                    1
                    (mkId 7002)
                    Counterparty.UnknownCounterparty
            let
                stopped =
                    JournalTemplateContext
                        chart
                        ( counterpartiesFrom
                            [ RegisterCounterparty supplier supplierInput
                            , Counterparty.DeactivateCounterparty supplier why
                            ]
                        )
            decide stopped (RegisterJournalTemplate (tid 1) input) emptyJournalTemplates
                `shouldRejectWith` CounterpartyUnavailableOnTemplateLine
                    1
                    supplier
                    Counterparty.InactiveCounterparty
        it "複数の明細の誤りをまとめて返す" $
            after
                []
                ( RegisterJournalTemplate
                    (tid 1)
                    input {
                        jtLines =
                            TemplateLine (aid 424242) Nothing Nothing Debit Nothing
                                :| [TemplateLine sgaGroup Nothing Nothing Credit Nothing]
                        }
                )
                `shouldBe` Left
                    [ UnknownAccountOnTemplateLine 1 (aid 424242)
                    , AggregateAccountOnTemplateLine 2 sgaGroup
                    ]

    describe "ChangeJournalTemplate（MS3 FR-MST-005）" $ do
        it "理由付きで変更でき、同じ ID で引ける" $ do
            let
                changed = input {jtName = "消耗品（改）"}
            after registered (ChangeJournalTemplate (tid 1) changed why)
                `shouldBe` Right [JournalTemplateChanged (tid 1) changed why]
            fmap
                (fmap journalTemplateContent)
                (templateOf (registered <> [ChangeJournalTemplate (tid 1) changed why]))
                `shouldBe` Right (Just changed)
        it "存在しない辞書の変更を拒否する" $
            after registered (ChangeJournalTemplate (tid 9) input why)
                `shouldRejectWith` JournalTemplateNotFound (tid 9)
        it "変更後の内容も検証する" $
            after registered (ChangeJournalTemplate (tid 1) input {jtName = ""} why)
                `shouldRejectWith` BlankJournalTemplateName
        it "内容が変わらない変更を拒否する" $
            after registered (ChangeJournalTemplate (tid 1) input why)
                `shouldRejectWith` JournalTemplateUnchanged (tid 1)
        it "使用を停止した辞書の内容も訂正できる" $
            after deactivated (ChangeJournalTemplate (tid 1) input {jtName = "訂正"} why)
                `shouldBe` Right [JournalTemplateChanged (tid 1) input {jtName = "訂正"} why]

    describe "DeactivateJournalTemplate / ReactivateJournalTemplate（MS4）" $ do
        it "使用停止は削除ではなく、理由を残して引ける" $ do
            fmap (fmap isActive) (templateOf deactivated) `shouldBe` Right (Just False)
            fmap (fmap journalTemplateStatus) (templateOf deactivated)
                `shouldBe` Right (Just (Inactive (reason "使わない")))
        it "使用停止済みの再停止を拒否する" $
            after deactivated (DeactivateJournalTemplate (tid 1) why)
                `shouldRejectWith` JournalTemplateAlreadyInactive (tid 1)
        it "再開できる" $
            fmap
                (fmap isActive)
                (templateOf (deactivated <> [ReactivateJournalTemplate (tid 1) why]))
                `shouldBe` Right (Just True)
        it "有効なものの再開を拒否する" $
            after registered (ReactivateJournalTemplate (tid 1) why)
                `shouldRejectWith` JournalTemplateAlreadyActive (tid 1)
        it "存在しない辞書の使用停止・再開を拒否する" $ do
            after [] (DeactivateJournalTemplate (tid 9) why)
                `shouldRejectWith` JournalTemplateNotFound (tid 9)
            after [] (ReactivateJournalTemplate (tid 9) why)
                `shouldRejectWith` JournalTemplateNotFound (tid 9)
        it "参照先が使えなくなっていたら再開を拒否する" $ do
            state <- case templatesAfter deactivated of
                Right s -> pure s
                Left es -> expectationFailure (show es) >> pure emptyJournalTemplates
            let
                stopped =
                    JournalTemplateContext
                        ( chartFrom
                            (standardChart <> [AddSubaccount bank bankSub "01" "みずほ銀行", DeactivateAccount supplies why])
                        )
                        (templateCounterparties ctx)
            decide stopped (ReactivateJournalTemplate (tid 1) why) state
                `shouldRejectWith` InactiveAccountOnTemplateLine 1 supplies

    describe "findJournalTemplateProblem" $ do
        it "有効・存在しない・使用停止を区別する" $ do
            fmap (`findJournalTemplateProblem` tid 1) (templatesAfter registered)
                `shouldBe` Right Nothing
            fmap (`findJournalTemplateProblem` tid 9) (templatesAfter registered)
                `shouldBe` Right (Just UnknownJournalTemplate)
            fmap (`findJournalTemplateProblem` tid 1) (templatesAfter deactivated)
                `shouldBe` Right (Just InactiveJournalTemplate)

    describe "expandTemplate（MS8：下書きを作るだけ）" $ do
        it "空欄の金額を埋めて、編集可能な下書きの入力を作る" $
            expand registered [(1, 3000), (2, 3000)]
                `shouldBe` Right
                    ( Right
                        DraftInput {
                            diKind = Regular
                            , diDate = day 2027 4 5
                            , diDescription = "消耗品の購入"
                            , diLines =
                                [ LineInput supplies Nothing Debit (pos 3000) (Just supplier) Nothing Nothing Nothing emptyLineTags
                                , LineInput bank (Just bankSub) Credit (pos 3000) Nothing Nothing Nothing Nothing emptyLineTags
                                ]
                            , diOrigin = Manual why
                            , diPostingKey = Nothing
                            , diReversal = Nothing
                            }
                    )
        it "固定した金額はそのまま使い、上書きもできる" $ do
            let
                setup = [RegisterJournalTemplate (tid 1) fixedInput]
            fmap (fmap (map liAmount . diLines)) (expand setup [])
                `shouldBe` Right (Right [pos 3000, pos 3000])
            fmap (fmap (map liAmount . diLines)) (expand setup [(1, 4000), (2, 4000)])
                `shouldBe` Right (Right [pos 4000, pos 4000])
        it "空欄の金額が埋まっていなければ、明細ごとに拒否する" $
            expand registered [(1, 3000)]
                `shouldBe` Right (Left [MissingAmountOnTemplateLine 2])
        it "存在しない明細への金額・同じ明細への二重の金額を拒否する" $ do
            expand registered [(1, 3000), (2, 3000), (3, 1)]
                `shouldBe` Right (Left [UnknownAmountLine 3])
            expand registered [(1, 3000), (1, 2000), (2, 3000)]
                `shouldBe` Right (Left [DuplicateAmountLine 1])
        it "摘要を上書きでき、空の上書きは拒否する" $ do
            found <- case templateOf registered of
                Right (Just t) -> pure t
                other -> expectationFailure (show other) >> error "unreachable"
            fmap
                diDescription
                (expandTemplate ctx (day 2027 4 5) (Just "4月分") [(1, pos 1), (2, pos 1)] why found)
                `shouldBe` Right "4月分"
            expandTemplate ctx (day 2027 4 5) (Just " ") [(1, pos 1), (2, pos 1)] why found
                `shouldBe` Left [BlankJournalTemplateDescription]
        it "使用を停止した辞書は展開できない" $
            expand deactivated [(1, 3000), (2, 3000)]
                `shouldBe` Right (Left [JournalTemplateInactive (tid 1)])
        it "展開の時点で参照先が使えなくなっていたら拒否する" $ do
            found <- case templateOf registered of
                Right (Just t) -> pure t
                other -> expectationFailure (show other) >> error "unreachable"
            let
                stopped =
                    JournalTemplateContext
                        ( chartFrom
                            (standardChart <> [AddSubaccount bank bankSub "01" "みずほ銀行", DeactivateAccount supplies why])
                        )
                        (templateCounterparties ctx)
            expandTemplate stopped (day 2027 4 5) Nothing [(1, pos 1), (2, pos 1)] why found
                `shouldBe` Left [InactiveAccountOnTemplateLine 1 supplies]
        it "展開しても辞書の状態は変わらない" $ do
            _ <- case expand registered [(1, 3000), (2, 3000)] of
                Right (Right _) -> pure ()
                other -> expectationFailure (show other)
            fmap (fmap journalTemplateContent) (templateOf registered) `shouldBe` Right (Just input)
            isNothing (findJournalTemplate (tid 2) emptyJournalTemplates) `shouldBe` True
    where
        creditLine = [TemplateLine bank Nothing Nothing Credit Nothing]
        isRight' = \case
            Right _ -> True
            Left _ -> False
