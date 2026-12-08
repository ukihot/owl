module Owl.Domain.OfficeSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec hiding (after)

import Owl.Domain.Office
import Support.Fixtures


oid :: Int -> OfficeId
oid = mkId


input :: OfficeInput
input = OfficeInput "本店" (OfficeAddress (Just "100-0001") ("東京都千代田区千代田1-1" :| [])) (day 2026 1 1)


-- | コマンドを順に適用した状態。途中で拒否されたら失敗の理由を返す。
officesFrom :: [OfficeCommand] -> Either [OfficeError] OfficeState
officesFrom = go emptyOffices
    where
        go state [] = Right state
        go state (c : cs) = decide c state >>= \events -> go (foldl' applyEvent state events) cs


after :: [OfficeCommand] -> OfficeCommand -> Either [OfficeError] [OfficeEvent]
after setup command = officesFrom setup >>= decide command


-- | 本店（主たる事業所）と支店の二つを持つ状態。
twoOffices :: [OfficeCommand]
twoOffices = [RegisterOffice (oid 1) input, RegisterOffice (oid 2) input {officeName = "支店"}]


primaryOf :: [OfficeCommand] -> Either [OfficeError] (Maybe OfficeId)
primaryOf commands = fmap officeId . findPrimaryOffice <$> officesFrom commands


spec :: Spec
spec = do
    describe "RegisterOffice（FR-MST-001）" $ do
        it "MS1 最初の事業所は主たる事業所になる" $
            primaryOf [RegisterOffice (oid 1) input] `shouldBe` Right (Just (oid 1))
        it "MS1 二つ目以降は主たる事業所にならない" $
            primaryOf twoOffices `shouldBe` Right (Just (oid 1))
        it "登録した事業所は開設中で、名称と住所を保持する" $ do
            let
                found = findOffice (oid 2) <$> officesFrom twoOffices
            fmap (fmap officeContent) found `shouldBe` Right (Just input {officeName = "支店"})
            fmap (fmap isOpen) found `shouldBe` Right (Just True)
        it "同じ ID の二重登録を拒否する" $
            after twoOffices (RegisterOffice (oid 1) input) `shouldRejectWith` DuplicateOfficeId (oid 1)
        it "空の名称を拒否する" $
            after [] (RegisterOffice (oid 1) input {officeName = "  "}) `shouldRejectWith` BlankOfficeName
        it "空の住所の行を拒否する" $
            after [] (RegisterOffice (oid 1) input {officeAddress = OfficeAddress Nothing (" " :| [])})
                `shouldRejectWith` BlankAddressLine
        it "名称と住所の誤りをまとめて返す" $
            after [] (RegisterOffice (oid 1) (OfficeInput "" (OfficeAddress Nothing ("" :| [])) (day 2026 1 1)))
                `shouldBe` Left [BlankOfficeName, BlankAddressLine]

    describe "ChangeOffice（MS3）" $ do
        it "名称・住所の変更は ID を変えず理由を記録する" $
            after twoOffices (ChangeOffice (oid 2) input {officeName = "大阪支店"} (reason "移転"))
                `shouldBe` Right [OfficeChanged (oid 2) input {officeName = "大阪支店"} (reason "移転")]
        it "未登録の事業所の変更を拒否する" $
            after twoOffices (ChangeOffice (oid 9) input (reason "x")) `shouldRejectWith` OfficeNotFound (oid 9)
        it "MS2 閉鎖日より後の開設日への変更を拒否する" $
            after
                (twoOffices <> [CloseOffice (oid 2) (day 2026 6 30) Nothing (reason "閉鎖")])
                (ChangeOffice (oid 2) input {openedOn = day 2026 7 1} (reason "訂正"))
                `shouldRejectWith` InvalidOfficeDates
        it "MS2 閉鎖日と同じ開設日への変更は受理する" $
            shouldAccept $
                after
                    (twoOffices <> [CloseOffice (oid 2) (day 2026 6 30) Nothing (reason "閉鎖")])
                    (ChangeOffice (oid 2) input {openedOn = day 2026 6 30} (reason "訂正"))
        it "空の名称への変更を拒否する" $
            after twoOffices (ChangeOffice (oid 2) input {officeName = ""} (reason "x"))
                `shouldRejectWith` BlankOfficeName

    describe "SetPrimaryOffice（MS1）" $ do
        it "旧事業所の解除と新事業所の指定を一つのイベントで行う" $
            after twoOffices (SetPrimaryOffice (oid 2) (reason "本店移転"))
                `shouldBe` Right [PrimaryOfficeChanged (oid 1) (oid 2) (reason "本店移転")]
        it "切替後の主たる事業所はちょうど一つ" $ do
            let
                commands = twoOffices <> [SetPrimaryOffice (oid 2) (reason "本店移転")]
            primaryOf commands `shouldBe` Right (Just (oid 2))
            fmap (length . filter isPrimary . findAllOffices) (officesFrom commands) `shouldBe` Right 1
        it "すでに主たる事業所なら拒否する" $
            after twoOffices (SetPrimaryOffice (oid 1) (reason "x"))
                `shouldRejectWith` InvalidPrimaryOffice AlreadyPrimary
        it "MS2 閉鎖済みの事業所は主たる事業所にできない" $
            after
                (twoOffices <> [CloseOffice (oid 2) (day 2026 6 30) Nothing (reason "閉鎖")])
                (SetPrimaryOffice (oid 2) (reason "x"))
                `shouldRejectWith` InvalidPrimaryOffice ClosedOfficeAsPrimary
        it "未登録の事業所を拒否する" $
            after twoOffices (SetPrimaryOffice (oid 9) (reason "x")) `shouldRejectWith` OfficeNotFound (oid 9)

    describe "CloseOffice（MS1, MS2）" $ do
        it "主たる事業所でない事業所を閉鎖する" $
            after twoOffices (CloseOffice (oid 2) (day 2026 6 30) Nothing (reason "閉鎖"))
                `shouldBe` Right [OfficeClosed (oid 2) (day 2026 6 30) (reason "閉鎖")]
        it "閉鎖した事業所は開設中でなく、閉鎖日を保持する" $ do
            let
                found =
                    findOffice (oid 2)
                        <$> officesFrom (twoOffices <> [CloseOffice (oid 2) (day 2026 6 30) Nothing (reason "閉鎖")])
            fmap (fmap isOpen) found `shouldBe` Right (Just False)
            fmap (fmap closedOn) found `shouldBe` Right (Just (Just (day 2026 6 30)))
        it "主たる事業所の閉鎖は、後継の指定と同じ判断で切り替える" $
            after twoOffices (CloseOffice (oid 1) (day 2026 6 30) (Just (oid 2)) (reason "移転"))
                `shouldBe` Right
                    [ PrimaryOfficeChanged (oid 1) (oid 2) (reason "移転")
                    , OfficeClosed (oid 1) (day 2026 6 30) (reason "移転")
                    ]
        it "主たる事業所の閉鎖後は後継が主たる事業所になる" $
            primaryOf (twoOffices <> [CloseOffice (oid 1) (day 2026 6 30) (Just (oid 2)) (reason "移転")])
                `shouldBe` Right (Just (oid 2))
        it "MS1 後継のない主たる事業所の閉鎖を拒否する" $
            after twoOffices (CloseOffice (oid 1) (day 2026 6 30) Nothing (reason "x"))
                `shouldRejectWith` InvalidPrimaryOffice SuccessorRequired
        it "MS1 最後の開設中の事業所の閉鎖を拒否する" $
            after [RegisterOffice (oid 1) input] (CloseOffice (oid 1) (day 2026 6 30) Nothing (reason "x"))
                `shouldRejectWith` InvalidPrimaryOffice SuccessorRequired
        it "自分自身を後継にできない" $
            after twoOffices (CloseOffice (oid 1) (day 2026 6 30) (Just (oid 1)) (reason "x"))
                `shouldRejectWith` InvalidPrimaryOffice SuccessorIsSelf
        it "閉鎖済みの後継を拒否する" $
            after
                ( twoOffices
                    <> [ RegisterOffice (oid 3) input {officeName = "倉庫"}
                       , CloseOffice (oid 3) (day 2026 3 31) Nothing (reason "閉鎖")
                       ]
                )
                (CloseOffice (oid 1) (day 2026 6 30) (Just (oid 3)) (reason "x"))
                `shouldRejectWith` InvalidPrimaryOffice ClosedOfficeAsPrimary
        it "未登録の後継を拒否する" $
            after twoOffices (CloseOffice (oid 1) (day 2026 6 30) (Just (oid 9)) (reason "x"))
                `shouldRejectWith` OfficeNotFound (oid 9)
        it "主たる事業所でない事業所の閉鎖に後継を付けたら拒否する" $
            after twoOffices (CloseOffice (oid 2) (day 2026 6 30) (Just (oid 1)) (reason "x"))
                `shouldRejectWith` InvalidPrimaryOffice SuccessorNotNeeded
        it "MS2 開設日より前の閉鎖日を拒否する" $
            after twoOffices (CloseOffice (oid 2) (day 2025 12 31) Nothing (reason "x"))
                `shouldRejectWith` InvalidOfficeDates
        it "MS2 開設日と同じ閉鎖日は受理する" $
            shouldAccept (after twoOffices (CloseOffice (oid 2) (day 2026 1 1) Nothing (reason "x")))
        it "閉鎖済みの事業所の再閉鎖を拒否する" $
            after
                (twoOffices <> [CloseOffice (oid 2) (day 2026 6 30) Nothing (reason "閉鎖")])
                (CloseOffice (oid 2) (day 2026 7 31) Nothing (reason "x"))
                `shouldRejectWith` OfficeAlreadyClosed (oid 2)
        it "未登録の事業所を拒否する" $
            after twoOffices (CloseOffice (oid 9) (day 2026 6 30) Nothing (reason "x"))
                `shouldRejectWith` OfficeNotFound (oid 9)

    describe "CHK-MST-01 事業所の整合" $ do
        it "正常な状態では問題がない" $
            fmap validateOffices (officesFrom twoOffices) `shouldBe` Right []
        it "事業所がない状態は主たる事業所がないとする" $
            validateOffices emptyOffices `shouldBe` [NoPrimaryOffice]
        it "主たる事業所が二つになる状態を検出する" $
            validateOffices
                ( foldl'
                    applyEvent
                    emptyOffices
                    [ OfficeRegistered (oid 1) input True
                    , OfficeRegistered (oid 2) input True
                    ]
                )
                `shouldBe` [ManyPrimaryOffices [oid 1, oid 2]]
        it "閉鎖済みの主たる事業所を検出する" $
            validateOffices
                ( foldl'
                    applyEvent
                    emptyOffices
                    [OfficeRegistered (oid 1) input True, OfficeClosed (oid 1) (day 2026 6 30) (reason "x")]
                )
                `shouldBe` [NoPrimaryOffice, ClosedPrimaryOffice (oid 1)]
