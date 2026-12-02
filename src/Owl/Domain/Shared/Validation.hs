-- | 失敗をすべて集める Applicative（設計書 3.5 規則2）。
module Owl.Domain.Shared.Validation
    ( Validation
    , ok
    , failure
    , check
    , toEither
    )
where


newtype Validation e a = Validation (Either e a)


instance Functor (Validation e) where
    fmap f (Validation x) = Validation (fmap f x)


instance Semigroup e => Applicative (Validation e) where
    pure = ok
    Validation (Left e1) <*> Validation (Left e2) = Validation (Left (e1 <> e2))
    Validation (Left e) <*> _ = Validation (Left e)
    Validation (Right f) <*> Validation x = Validation (fmap f x)


ok :: a -> Validation e a
ok = Validation . Right


failure :: e -> Validation e a
failure = Validation . Left


check :: Bool -> e -> Validation [e] ()
check True _ = ok ()
check False e = failure [e]


toEither :: Validation e a -> Either e a
toEither (Validation x) = x
