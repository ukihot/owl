-- | 復旧コードの語彙ファイルの探索（datadir が無い開発時の実行でも見つける）。
module Infrastructure.Crypto.RecoverySpec (spec) where

import Test.Hspec

import Infrastructure.Crypto.Recovery (dictionaryCandidates)


spec :: Spec
spec = describe "T6-02 dictionaryCandidates" $ do
    it "puts the installed data file first" $
        take 1 (dictionaryCandidates "/usr/share/owl/data/bip39-english.txt" "/repo/dist/owl" "/repo")
            `shouldBe` ["/usr/share/owl/data/bip39-english.txt"]
    it "searches ancestors of the executable and the working directory" $ do
        let
            candidates = dictionaryCandidates "/none/data/bip39-english.txt" "/repo/dist-newstyle/build/owl" "/repo/work"
        candidates `shouldContain` ["/repo/data/bip39-english.txt"]
        candidates `shouldContain` ["/repo/work/data/bip39-english.txt"]
