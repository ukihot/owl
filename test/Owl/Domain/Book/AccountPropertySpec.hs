{- | 勘定科目のモデルベース性質テスト（設計書 6.1.2 A1〜A3）。
任意のコマンド列を流し、受理されたものだけを適用した後も、科目表の不変条件が常に成り立つ。
-}
module Owl.Domain.Book.AccountPropertySpec (spec) where

import Data.List (nub)
import Data.Maybe (isJust)
import Test.Hspec
import Test.QuickCheck

import Data.Text qualified as T

import Owl.Domain.Book.Account
import Support.Fixtures


-- 既存の科目と、新しく追加し得る識別子の小さな集合（衝突・循環が起きやすいようにする）
idPool :: [AccountId]
idPool =
    [assetsRoot, expensesRoot, currentAssets, cashGroup, sgaGroup, bank, supplies, payable]
        <> map aid [9001 .. 9006]


-- | 妥当なコマンドと不正なコマンドを半々に生成する（空虚な成功を防ぐ）。
anyCommand :: Gen AccountCommand
anyCommand = frequency [(1, plausible), (1, arbitraryCommand)]


-- | 多くが受理される形：新しい ID・新しいコード・集計科目の下・余計な指定なし。
plausible :: Gen AccountCommand
plausible =
    oneof
        [ AddAccount <$> elements newIds <*> (leafOrGroup <$> freshCode <*> elements aggregates <*> arbitrary)
        , RenameAccount <$> elements idPool <*> freshCode <*> pure "名前" <*> pure why
        , MoveAccount <$> elements (supplies : newIds) <*> elements [sgaGroup, expensesRoot] <*> pure why
        , DeactivateAccount <$> elements (supplies : newIds) <*> pure why
        , ReactivateAccount <$> elements (supplies : newIds) <*> pure why
        ]
    where
        leafOrGroup c p isLeaf = NewAccount c "x" (Just p) Nothing isLeaf False False False
        aggregates = [expensesRoot, sgaGroup] <> newIds


-- | 制約を無視した任意の形（多くが拒否される）。
arbitraryCommand :: Gen AccountCommand
arbitraryCommand =
    oneof
        [ AddAccount <$> elements idPool <*> newAccount
        , RenameAccount <$> elements idPool <*> code' <*> elements ["名前", " "] <*> pure why
        , MoveAccount <$> elements idPool <*> elements idPool <*> pure why
        , DeactivateAccount <$> elements idPool <*> pure why
        , ReactivateAccount <$> elements idPool <*> pure why
        ]
    where
        code' = elements (map (T.pack . show) [1012 :: Int, 5110, 9001, 9002, 9003] <> ["", "51"])
        newAccount =
            NewAccount
                <$> code'
                <*> elements ["x", ""]
                <*> frequency [(1, pure Nothing), (6, Just <$> elements idPool)]
                <*> frequency [(4, pure Nothing), (1, Just <$> elements [minBound .. maxBound])]
                <*> arbitrary
                <*> arbitrary
                <*> arbitrary
                <*> arbitrary


newIds :: [AccountId]
newIds = map aid [9001 .. 9006]


freshCode :: Gen T.Text
freshCode = T.pack . show <$> chooseInt (6000, 6999)


-- | 受理されたコマンドだけを適用し、各コマンドの受理・拒否を記録する。
runAll :: [AccountCommand] -> (ChartState, [Bool])
runAll = foldl step (stdChart, [])
    where
        step (c, rs) cmd = case decide (const unused) cmd c of
            Right ev -> (applyEvent c ev, rs <> [True])
            Left _ -> (c, rs <> [False])


invariants :: ChartState -> Property
invariants c =
    counterexample "A1 codes are unique" (length codes === length (nub codes))
        .&&. counterexample
            "A2 one root per accountType, roots are aggregates"
            ( conjoin [length [r | r <- roots, accountType r == e] <= 1 | e <- [minBound .. maxBound]]
                .&&. all (not . postable) roots
            )
        .&&. counterexample
            "A2 every parent exists, shares the accountType and is not postable"
            (conjoin (map parentOk accounts))
        .&&. counterexample "A2 no cycles" (all (acyclic []) accounts)
        .&&. counterexample
            "open-item/reconcilable only on postable"
            (all (\a -> postable a || not (openItem a || reconcilable a)) accounts)
    where
        accounts = findAllAccounts c
        codes = map code accounts
        roots = [a | a <- accounts, parent a == Nothing]
        parentOk a = case parent a of
            Nothing -> property True
            Just p -> case findAccount p c of
                Nothing -> counterexample ("missing parent of " <> show (code a)) False
                Just pa -> accountType pa === accountType a .&&. not (postable pa)
        acyclic seen a
            | accountId a `elem` seen = False
            | otherwise = maybe True (acyclic (accountId a : seen)) (parent a >>= (`findAccount` c))


spec :: Spec
spec = describe "P-06（科目） 任意のコマンド列の後も A1〜A3 が成り立つ" $ do
    it "property: invariants hold after every accepted command" $
        checkCoverage $
            forAll (listOf1 anyCommand) $ \cmds ->
                let
                    (c, rs) = runAll cmds
                    ratio p = fromIntegral (length (filter p rs)) / fromIntegral (length rs) :: Double
                in
                    cover 20 (ratio id >= 0.2) "at least 20% accepted" $
                        cover 20 (ratio not >= 0.2) "at least 20% rejected" $
                            invariants c
    it "property: every accepted AddAccount makes the account findable by id and code" $
        property $
            forAll anyCommand $ \cmd -> case (cmd, decide (const unused) cmd stdChart) of
                (AddAccount i _, Right ev) ->
                    let
                        c = applyEvent stdChart ev
                    in
                        isJust (findAccount i c)
                            .&&. (fmap code (findAccount i c) >>= (`findAccountByCode` c) . id) === findAccount i c
                _ -> property True
