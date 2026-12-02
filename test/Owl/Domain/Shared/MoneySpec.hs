module Owl.Domain.Shared.MoneySpec (spec) where

import Test.Hspec
import Test.QuickCheck hiding (Positive, getPositive)

import Owl.Domain.Shared.Money


yen :: Integer -> Money
yen = Money JPY


spec :: Spec
spec = do
    describe "DR-002 DR-003 parseCurrency" $ do
        it "accepts JPY" $ parseCurrency "JPY" `shouldBe` Right JPY
        it "rejects unsupported currency USD (DR-003)" $
            parseCurrency "USD" `shouldBe` Left (UnsupportedCurrency "USD")
        it "rejects lowercase code (ISO 4217 is upper case)" $
            parseCurrency "jpy" `shouldBe` Left (UnsupportedCurrency "jpy")
        it "rejects empty code" $ parseCurrency "" `shouldBe` Left (UnsupportedCurrency "")
        it "rejects code with surrounding spaces" $
            parseCurrency " JPY " `shouldBe` Left (UnsupportedCurrency " JPY ")

    describe "FR-JNL-004 mkPositive" $ do
        it "accepts 1 yen" $ fmap toMoney (mkPositive (yen 1)) `shouldBe` Right (yen 1)
        it "rejects zero" $ mkPositive (yen 0) `shouldBe` Left (NonPositiveAmount (yen 0))
        it "rejects negative" $ mkPositive (yen (-1)) `shouldBe` Left (NonPositiveAmount (yen (-1)))
        it "property: succeeds iff amount > 0" $ property $ \n ->
            either (const False) (const True) (mkPositive (yen n)) === (n > 0)

    describe "DR-001 plus" $ do
        it "adds same currency exactly" $ plus (yen 100) (yen 23) `shouldBe` Right (yen 123)
        it "property: addition preserves the exact value" $ property $ \a b ->
            plus (yen a) (yen b) === Right (yen (a + b))
        it "property: addition is associative" $ property $ \a b c ->
            (plus (yen a) (yen b) >>= \ab -> plus ab (yen c)) === (plus (yen b) (yen c) >>= plus (yen a))
        it "property: addition is commutative" $ property $ \a b ->
            plus (yen a) (yen b) === plus (yen b) (yen a)
        it "property: zero is the additive identity" $ property $ \a ->
            plus (yen a) (yen 0) === Right (yen a)
        it "property: opposite amounts cancel out" $ property $ \a ->
            plus (yen a) (yen (negate a)) === Right (yen 0)
        it "does not overflow at large amounts" $
            plus (yen (10 ^ (30 :: Int))) (yen 1) `shouldBe` Right (yen (10 ^ (30 :: Int) + 1))
        it "does not overflow below Int64 minimum" $
            plus (yen (negate (2 ^ (63 :: Int)))) (yen (-1))
                `shouldBe` Right (yen (negate (2 ^ (63 :: Int)) - 1))

    describe "DR-004 FR-TRC-014 calculateRounding" $ do
        let
            r m x = fst (calculateRounding m x)
            anyMode = elements [Down, Up, HalfUp, HalfEven]
        it "Down truncates toward zero (positive)" $ r Down 2.9 `shouldBe` 2
        it "Down truncates toward zero (negative)" $ r Down (-2.9) `shouldBe` (-2)
        it "Up rounds away from zero (positive)" $ r Up 2.1 `shouldBe` 3
        it "Up rounds away from zero (negative)" $ r Up (-2.1) `shouldBe` (-3)
        it "HalfUp rounds .5 away from zero" $ (r HalfUp 2.5, r HalfUp (-2.5)) `shouldBe` (3, -3)
        it "HalfUp rounds below half down" $ r HalfUp 2.4999 `shouldBe` 2
        it "HalfEven rounds .5 to even" $
            (r HalfEven 2.5, r HalfEven 3.5, r HalfEven (-2.5)) `shouldBe` (2, 4, -2)
        it "matches the specification table (Down/Up/HalfUp/HalfEven)" $
            [ (x, r Down x, r Up x, r HalfUp x, r HalfEven x) | x <- [2.1, 2.5, 2.9, 3.5, -2.1, -2.5, -2.9, -3.5]
            ]
                `shouldBe` [ (2.1, 2, 3, 2, 2)
                           , (2.5, 2, 3, 3, 2)
                           , (2.9, 2, 3, 3, 3)
                           , (3.5, 3, 4, 4, 4)
                           , (-2.1, -2, -3, -2, -2)
                           , (-2.5, -2, -3, -3, -2)
                           , (-2.9, -2, -3, -3, -3)
                           , (-3.5, -3, -4, -4, -4)
                           ]
        it "exact integers are unchanged in every method" $
            map (`r` 7) [Down, Up, HalfUp, HalfEven] `shouldBe` [7, 7, 7, 7]
        it "records exact value, result and method in the trace" $
            snd (calculateRounding HalfUp (10 / 3)) `shouldBe` RoundingResult (10 / 3) 3 HalfUp
        it "property: the trace always holds the exact input and the returned result" $
            property $
                forAll anyMode $ \m (x :: Rational) ->
                    let (n, tr) = calculateRounding m x in (exact tr, rounded tr, method tr) === (x, n, m)
        it "property: rounding error is less than one minor unit" $
            property $
                forAll anyMode $
                    \m (x :: Rational) -> abs (fromInteger (r m x) - x) < 1
        it "property: nearest rounding error is at most half a unit" $
            property $
                forAll (elements [HalfUp, HalfEven]) $
                    \m (x :: Rational) -> abs (fromInteger (r m x) - x) <= 1 / 2
        it "property: rounding is sign-symmetric" $
            property $
                forAll anyMode $
                    \m (x :: Rational) -> r m (negate x) === negate (r m x)
        it "property: Down never moves away from zero, Up never toward zero" $
            property $
                \(x :: Rational) -> abs (fromInteger (r Down x)) <= abs x .&&. abs (fromInteger (r Up x)) >= abs x
