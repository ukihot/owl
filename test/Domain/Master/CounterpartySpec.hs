module Domain.Master.CounterpartySpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing)
import Test.Hspec hiding (after)
import Test.QuickCheck (choose, cover, elements, forAll, listOf, oneof, vectorOf, (===))

import Data.Text qualified as T

import Domain.Master.Counterparty
import Support.Fixtures


cid :: Int -> CounterpartyId
cid = mkId


input :: CounterpartyInput
input = CounterpartyInput "株式会社東京商事" (Just "トウキョウショウジ") Nothing (Supplier :| [])


-- | コマンドを順に適用した状態。途中で拒否されたら失敗の理由を返す。
partiesAfter :: [CounterpartyCommand] -> Either [CounterpartyError] CounterpartyState
partiesAfter = go emptyCounterparties
    where
        go state [] = Right state
        go state (c : cs) = decide c state >>= \events -> go (foldl' applyEvent state events) cs


after
    :: [CounterpartyCommand] -> CounterpartyCommand -> Either [CounterpartyError] [CounterpartyEvent]
after setup command = partiesAfter setup >>= decide command


registered :: [CounterpartyCommand]
registered = [RegisterCounterparty (cid 1) input]


deactivated :: [CounterpartyCommand]
deactivated = registered <> [DeactivateCounterparty (cid 1) (reason "取引終了")]


usability
    :: [CounterpartyCommand] -> CounterpartyId -> Either [CounterpartyError] (Maybe CounterpartyProblem)
usability setup i = findCounterpartyProblem i <$> partiesAfter setup


spec :: Spec
spec = do
    describe "InvoiceRegistrationNumber（MS7 FR-MST-004）" $ do
        it "T と 13 桁の ASCII 数字を受理する" $
            fmap registrationNumberText (mkInvoiceRegistrationNumber "T1234567890123")
                `shouldBe` Just "T1234567890123"
        it "12 桁（桁不足）を拒否する" $
            mkInvoiceRegistrationNumber "T123456789012" `shouldBe` Nothing
        it "14 桁（桁過剰）を拒否する" $
            mkInvoiceRegistrationNumber "T12345678901234" `shouldBe` Nothing
        it "T 以外の接頭辞を拒否する" $ do
            mkInvoiceRegistrationNumber "t1234567890123" `shouldBe` Nothing
            mkInvoiceRegistrationNumber "X1234567890123" `shouldBe` Nothing
            mkInvoiceRegistrationNumber "1234567890123" `shouldBe` Nothing
        it "全角数字（非 ASCII 数字）を拒否する" $
            mkInvoiceRegistrationNumber "T１２３４５６７８９０１２３" `shouldBe` Nothing
        it "アラビア・インド数字（非 ASCII の数字）を拒否する" $
            mkInvoiceRegistrationNumber ("T" <> T.replicate 13 "\x0663") `shouldBe` Nothing
        it "空白や区切りを含むものを拒否する" $ do
            mkInvoiceRegistrationNumber "T 1234567890123" `shouldBe` Nothing
            mkInvoiceRegistrationNumber "T1234-567890123" `shouldBe` Nothing
            mkInvoiceRegistrationNumber "" `shouldBe` Nothing
        it "MS7 受理するのは T と 13 桁の ASCII 数字だけ（性質）" $
            forAll candidates \raw ->
                let
                    wellFormed = case T.uncons raw of
                        Just ('T', digits) -> T.length digits == 13 && T.all (`elem` ['0' .. '9']) digits
                        _ -> False
                in
                    cover 20 wellFormed "形式どおり"
                        $ cover 20 (not wellFormed) "形式違い"
                        $ isJust (mkInvoiceRegistrationNumber raw) === wellFormed

    describe "RegisterCounterparty（FR-MST-004）" $ do
        it "登録した取引先は有効で、内容を保持する" $ do
            let
                found = findCounterparty (cid 1) <$> partiesAfter registered
            fmap (fmap counterpartyContent) found `shouldBe` Right (Just input)
            fmap (fmap isActive) found `shouldBe` Right (Just True)
        it "複数の区分を持てる" $
            after [] (RegisterCounterparty (cid 1) input {counterpartyRoles = Customer :| [Supplier]})
                `shouldBe` Right [CounterpartyRegistered (cid 1) input {counterpartyRoles = Customer :| [Supplier]}]
        it "同じ ID の二重登録を拒否する" $
            after registered (RegisterCounterparty (cid 1) input)
                `shouldRejectWith` DuplicateCounterpartyId (cid 1)
        it "空の名称を拒否する" $
            after [] (RegisterCounterparty (cid 1) input {counterpartyName = " "})
                `shouldRejectWith` BlankCounterpartyName
        it "空のフリガナを拒否する（フリガナがないときは Nothing）" $
            after [] (RegisterCounterparty (cid 1) input {counterpartyKana = Just ""})
                `shouldRejectWith` BlankCounterpartyKana
        it "同じ区分の重複を拒否する" $
            after [] (RegisterCounterparty (cid 1) input {counterpartyRoles = Customer :| [Customer]})
                `shouldRejectWith` DuplicateCounterpartyRole Customer
        it "名称とフリガナの誤りをまとめて返す" $
            after [] (RegisterCounterparty (cid 1) input {counterpartyName = "", counterpartyKana = Just " "})
                `shouldBe` Left [BlankCounterpartyName, BlankCounterpartyKana]

    describe "ChangeCounterparty（MS3 FR-MST-004）" $ do
        it "理由付きで名称を変更できる" $
            after registered (ChangeCounterparty (cid 1) input {counterpartyName = "東京商事株式会社"} (reason "商号変更"))
                `shouldBe` Right
                    [CounterpartyChanged (cid 1) input {counterpartyName = "東京商事株式会社"} (reason "商号変更")]
        it "AC-095 名称を変えても同じ ID で引ける" $
            fmap
                (fmap counterpartyContent . findCounterparty (cid 1))
                (partiesAfter (registered <> [ChangeCounterparty (cid 1) input {counterpartyName = "新"} why]))
                `shouldBe` Right (Just input {counterpartyName = "新"})
        it "存在しない取引先の変更を拒否する" $
            after registered (ChangeCounterparty (cid 9) input why)
                `shouldRejectWith` CounterpartyNotFound (cid 9)
        it "変更後の内容も自己検証する" $
            after registered (ChangeCounterparty (cid 1) input {counterpartyName = ""} why)
                `shouldRejectWith` BlankCounterpartyName
        it "内容が変わらない変更を拒否する" $
            after registered (ChangeCounterparty (cid 1) input why)
                `shouldRejectWith` CounterpartyUnchanged (cid 1)
        it "無効化した取引先の内容も訂正できる（参照を表示するため）" $
            after deactivated (ChangeCounterparty (cid 1) input {counterpartyName = "訂正"} why)
                `shouldBe` Right [CounterpartyChanged (cid 1) input {counterpartyName = "訂正"} why]

    describe "DeactivateCounterparty / ReactivateCounterparty（MS4 AC-096）" $ do
        it "無効化は削除ではなく、取引先は引ける" $
            fmap (fmap isActive . findCounterparty (cid 1)) (partiesAfter deactivated)
                `shouldBe` Right (Just False)
        it "無効化の理由を残す" $
            fmap (fmap counterpartyStatus . findCounterparty (cid 1)) (partiesAfter deactivated)
                `shouldBe` Right (Just (Inactive (reason "取引終了")))
        it "無効化済みの再無効化を拒否する" $
            after deactivated (DeactivateCounterparty (cid 1) why)
                `shouldRejectWith` CounterpartyAlreadyInactive (cid 1)
        it "再有効化できる" $
            fmap
                (fmap isActive . findCounterparty (cid 1))
                (partiesAfter (deactivated <> [ReactivateCounterparty (cid 1) why]))
                `shouldBe` Right (Just True)
        it "有効なものの再有効化を拒否する" $
            after registered (ReactivateCounterparty (cid 1) why)
                `shouldRejectWith` CounterpartyAlreadyActive (cid 1)
        it "存在しない取引先の無効化・再有効化を拒否する" $ do
            after [] (DeactivateCounterparty (cid 9) why) `shouldRejectWith` CounterpartyNotFound (cid 9)
            after [] (ReactivateCounterparty (cid 9) why) `shouldRejectWith` CounterpartyNotFound (cid 9)

    describe "findCounterpartyProblem（MS4 J13：新しい参照に使えるか）" $ do
        it "有効な取引先は使える" $
            usability registered (cid 1) `shouldBe` Right Nothing
        it "存在しない ID は使えない" $
            usability registered (cid 9) `shouldBe` Right (Just UnknownCounterparty)
        it "無効化した取引先は使えない" $
            usability deactivated (cid 1) `shouldBe` Right (Just InactiveCounterparty)
        it "再有効化すれば使える" $
            usability (deactivated <> [ReactivateCounterparty (cid 1) why]) (cid 1) `shouldBe` Right Nothing
        it "無効化しても取引先自体は引ける（過去の参照を表示できる）" $
            fmap (isNothing . findCounterparty (cid 1)) (partiesAfter deactivated) `shouldBe` Right False
    where
        candidates =
            oneof
                [ ("T" <>) . T.pack <$> vectorOf 13 (elements ['0' .. '9'])
                , T.pack <$> listOf (elements ("T0123456789１x -" :: String))
                , ("T" <>) . T.pack <$> (choose (10, 16) >>= \n -> vectorOf n (elements ['0' .. '9']))
                ]
