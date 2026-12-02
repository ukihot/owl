-- | Port：リクエストの値の詰め替えと参照の解決。
module Owl.Application.Port.ResolveSpec (spec) where

import Test.Hspec

import Owl.Application.Port.Resolve.Error
import Owl.Application.Port.Resolve.Reference
import Owl.Application.Port.Resolve.Value
import Owl.Domain.Book
import Support.AppFixtures


spec :: Spec
spec = do
    describe "値の詰め替え" $ do
        it "resolves an account by its code" $ do
            s <- bookCreated
            fmap (const ()) (resolveAccount (bookChart s) "5110") `shouldBe` Right ()
        it "rejects an unknown account code" $ do
            s <- bookCreated
            resolveAccount (bookChart s) "9999" `shouldBe` Left [UnknownAccountCode "9999"]
        it "rejects an empty reason, naming the field" $
            resolveReason "reason" "  " `shouldBe` Left [EmptyReason "reason"]
        it "rejects a zero amount" $ resolveAmount 0 `shouldBe` Left [NonPositiveAmount 0]
        it "rejects a negative amount" $ resolveAmount (-1) `shouldBe` Left [NonPositiveAmount (-1)]

    describe "参照の解決" $ do
        it "rejects an unknown reference" $ do
            s <- bookCreated
            resolveEntry (bookLedger s) "JE-00000000" `shouldBe` Left [UnknownReference "JE-00000000"]
        it "rejects a reference of another kind" $ do
            s <- bookCreated
            resolveEntry (bookLedger s) "DEC-00000000" `shouldBe` Left [WrongReferenceKind "DEC-00000000"]
        it "rejects a malformed reference" $ do
            s <- bookCreated
            resolveEntry (bookLedger s) "../x" `shouldBe` Left [MalformedReference "../x"]

    describe "短縮 ID は誤った記録に解決されない（CLAUDE.md §7, UX-015）" $ do
        it "the display form in a response always resolves back to the same record" $ do
            sc <- scenario
            fmap
                (displayEntryIn (bookLedger (scState sc)))
                (resolveEntry (bookLedger (scState sc)) (scPurchase sc))
                `shouldBe` Right (scPurchase sc)
        it "a short id that has since become ambiguous is rejected, never guessed" $ do
            sc <- scenario
            if scStalePurchase sc == scPurchase sc
                then pendingWith "the short ids did not collide in this fixture"
                else
                    resolveEntry (bookLedger (scState sc)) (scStalePurchase sc)
                        `shouldSatisfy` \case Left [AmbiguousReference _ (_ : _ : _)] -> True; _ -> False
