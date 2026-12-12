module Domain.ContractSpec (spec) where

import Test.Hspec hiding (after)

import Domain.Contract
import Support.Fixtures


cid :: Int -> ContractId
cid = mkId


ctx :: ContractContext
ctx = ContractContext (const True)


noCounterpartyCtx :: ContractContext
noCounterpartyCtx = ContractContext (const False)


rent :: ContractInput
rent =
    ContractInput {
        contractTitle = "事務所の賃貸借"
        , contractKind = LeaseContract
        , contractCounterparty = Just (mkId 100)
        , contractStartsOn = day 2026 4 1
        , contractEndsOn = Just (day 2028 3 31)
        , contractRenewal = AutoRenewal 24
        , contractNoticeDays = 90
        , contractPayment = Just (PaymentTerms (yen 120000) (BillingCycle 1) (day 2026 4 30))
        , contractNote = Nothing
        }


contractsFrom :: [ContractCommand] -> Either [ContractError] ContractState
contractsFrom = go emptyContracts
    where
        go state [] = Right state
        go state (c : cs) = decide ctx c state >>= \events -> go (foldl' applyEvent state events) cs


after :: [ContractCommand] -> ContractCommand -> Either [ContractError] [ContractEvent]
after setup command = contractsFrom setup >>= decide ctx command


registered :: Maybe Contract
registered = either (const Nothing) (findContract (cid 1)) (contractsFrom [RegisterContract (cid 1) rent])


spec :: Spec
spec = do
    describe "CT1 CT2 CT3 FR-CTR-001 RegisterContract" $ do
        it "登録した契約を保持する" $
            fmap contractContent registered `shouldBe` Just rent
        it "同じIDの二重登録を拒否する" $
            after [RegisterContract (cid 1) rent] (RegisterContract (cid 1) rent)
                `shouldRejectWith` DuplicateContractId (cid 1)
        it "空の題名を拒否する" $
            after [] (RegisterContract (cid 1) rent {contractTitle = "  "})
                `shouldRejectWith` BlankContractTitle
        it "終了日が開始日より前なら拒否する" $
            after [] (RegisterContract (cid 1) rent {contractEndsOn = Just (day 2026 3 31)})
                `shouldRejectWith` InvalidContractDates
        it "終了日=開始日は受け付ける（境界）" $
            shouldAccept (after [] (RegisterContract (cid 1) rent {contractEndsOn = Just (day 2026 4 1)}))
        it "負の申出期限日数を拒否する" $
            after [] (RegisterContract (cid 1) rent {contractNoticeDays = -1})
                `shouldRejectWith` InvalidNoticeDays
        it "申出期限0日は受け付ける（境界）" $
            shouldAccept (after [] (RegisterContract (cid 1) rent {contractNoticeDays = 0}))
        it "自動更新の月数が0以下なら拒否する" $
            after [] (RegisterContract (cid 1) rent {contractRenewal = AutoRenewal 0})
                `shouldRejectWith` InvalidRenewalMonths
        it "支払周期0を拒否する" $
            after
                []
                ( RegisterContract
                    (cid 1)
                    rent {contractPayment = Just (PaymentTerms (yen 100) (BillingCycle 0) (day 2026 4 30))}
                )
                `shouldRejectWith` InvalidPaymentTerms
        it "支払額0を拒否する" $
            after
                []
                ( RegisterContract
                    (cid 1)
                    rent {contractPayment = Just (PaymentTerms (yen 0) (BillingCycle 1) (day 2026 4 30))}
                )
                `shouldRejectWith` InvalidPaymentTerms
        it "初回支払日が開始日より前なら拒否する" $
            after
                []
                ( RegisterContract
                    (cid 1)
                    rent {contractPayment = Just (PaymentTerms (yen 100) (BillingCycle 1) (day 2026 3 31))}
                )
                `shouldRejectWith` InvalidPaymentTerms
        it "存在しない取引先を拒否する" $ do
            let
                result = decide noCounterpartyCtx (RegisterContract (cid 1) rent) emptyContracts
            result `shouldRejectWith` ContractCounterpartyNotFound (mkId 100)
        it "取引先なしの契約は受け付ける" $
            shouldAccept (after [] (RegisterContract (cid 1) rent {contractCounterparty = Nothing}))
        it "複数の誤りをまとめて返す" $
            after [] (RegisterContract (cid 1) rent {contractTitle = "", contractNoticeDays = -1})
                `shouldBe` Left [BlankContractTitle, InvalidNoticeDays]
        it "CT2 負の支払額と負の自動更新月数を拒否する" $ do
            after
                []
                ( RegisterContract
                    (cid 1)
                    rent {contractPayment = Just (PaymentTerms (yen (-100)) (BillingCycle 1) (day 2026 4 30))}
                )
                `shouldRejectWith` InvalidPaymentTerms
            after [] (RegisterContract (cid 1) rent {contractRenewal = AutoRenewal (-12)})
                `shouldRejectWith` InvalidRenewalMonths
        it "CT2 支払額1円は受け付ける（境界・完全性）" $
            shouldAccept
                ( after
                    []
                    ( RegisterContract
                        (cid 1)
                        rent {contractPayment = Just (PaymentTerms (yen 1) (BillingCycle 1) (day 2026 4 30))}
                    )
                )
    describe "CT4 FR-CTR-002 ChangeContract / TerminateContract" $ do
        it "変更が反映される" $ do
            let
                changed = rent {contractTitle = "新事務所の賃貸借"}
                found =
                    findContract (cid 1)
                        <$> contractsFrom [RegisterContract (cid 1) rent, ChangeContract (cid 1) changed why]
            fmap (fmap contractContent) found `shouldBe` Right (Just changed)
        it "存在しない契約の変更を拒否する" $
            after [] (ChangeContract (cid 9) rent why) `shouldRejectWith` ContractNotFound (cid 9)
        it "解約後は有効でなくなる（解約日当日を含む）" $ do
            let
                found =
                    findContract (cid 1)
                        <$> contractsFrom
                            [RegisterContract (cid 1) rent, TerminateContract (cid 1) (day 2027 1 15) why]
            fmap (fmap (isActiveOn (day 2027 1 14))) found `shouldBe` Right (Just True)
            fmap (fmap (isActiveOn (day 2027 1 15))) found `shouldBe` Right (Just False)
        it "二重の解約を拒否する" $
            after
                [RegisterContract (cid 1) rent, TerminateContract (cid 1) (day 2027 1 15) why]
                (TerminateContract (cid 1) (day 2027 2 1) why)
                `shouldRejectWith` ContractAlreadyTerminated (cid 1)
        it "開始日より前の解約日を拒否する" $
            after [RegisterContract (cid 1) rent] (TerminateContract (cid 1) (day 2026 3 31) why)
                `shouldRejectWith` InvalidContractDates
        it "存在しない契約の解約を拒否する" $
            after [] (TerminateContract (cid 9) (day 2027 1 15) why)
                `shouldRejectWith` ContractNotFound (cid 9)
        it "不正な内容への変更を拒否し、元の契約を保持する" $ do
            after [RegisterContract (cid 1) rent] (ChangeContract (cid 1) rent {contractTitle = ""} why)
                `shouldRejectWith` BlankContractTitle
            fmap contractContent registered `shouldBe` Just rent
        it "変更と解約は理由付きイベントとして経緯が残る" $ do
            let
                changed = rent {contractTitle = "新事務所の賃貸借"}
            after
                [RegisterContract (cid 1) rent, ChangeContract (cid 1) changed why]
                (TerminateContract (cid 1) (day 2027 1 15) why)
                `shouldBe` Right [ContractTerminated (cid 1) (day 2027 1 15) why]
            contractsFrom [RegisterContract (cid 1) rent, ChangeContract (cid 1) changed why]
                `shouldSatisfy` either (const False) (\s -> fmap contractContent (findContract (cid 1) s) == Just changed)
    describe "FR-CTR-003 isActiveOn / noticeDeadline" $ do
        it "開始日前は有効でない、開始日当日は有効" $ do
            fmap (isActiveOn (day 2026 3 31)) registered `shouldBe` Just False
            fmap (isActiveOn (day 2026 4 1)) registered `shouldBe` Just True
        it "期間満了日当日は有効、翌日は有効でない" $ do
            fmap (isActiveOn (day 2028 3 31)) registered `shouldBe` Just True
            fmap (isActiveOn (day 2028 4 1)) registered `shouldBe` Just False
        it "申出期限は満了日の90日前" $
            fmap noticeDeadline registered `shouldBe` Just (Just (day 2028 1 1))
        it "期間の定めがなければ申出期限はない" $ do
            let
                found =
                    findContract (cid 1)
                        <$> contractsFrom [RegisterContract (cid 1) rent {contractEndsOn = Nothing}]
            fmap (fmap noticeDeadline) found `shouldBe` Right (Just Nothing)
    describe "FR-CTR-003 paymentDaysBetween" $ do
        it "月払いの支払予定日を生成する（月末の繰り上げなし）" $
            fmap (paymentDaysBetween (day 2026 4 1) (day 2026 7 31)) registered
                `shouldBe` Just [day 2026 4 30, day 2026 5 30, day 2026 6 30, day 2026 7 30]
        it "期間の境界を含む" $
            fmap (paymentDaysBetween (day 2026 4 30) (day 2026 4 30)) registered
                `shouldBe` Just [day 2026 4 30]
        it "契約終了日を過ぎた支払予定は含めない" $ do
            let
                days = paymentDaysBetween (day 2028 1 1) (day 2028 12 31) <$> registered
            days `shouldBe` Just [day 2028 1 30, day 2028 2 29, day 2028 3 30]
        it "支払条件がなければ空" $ do
            let
                found =
                    findContract (cid 1)
                        <$> contractsFrom [RegisterContract (cid 1) rent {contractPayment = Nothing}]
            fmap (fmap (paymentDaysBetween (day 2026 1 1) (day 2027 1 1))) found
                `shouldBe` Right (Just [])
