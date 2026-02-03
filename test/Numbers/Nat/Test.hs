{-# LANGUAGE TemplateHaskell #-}

module Numbers.Nat.Test ( runNatTests ) where

import Test.QuickCheck
    ( Arbitrary(arbitrary),
      NonNegative(..),
      quickCheckAll,
      Gen,
      Positive(getPositive) )
import Numbers.Nat ( Nat )

newtype AnyNat = AnyNat Nat deriving Show
newtype PositiveNat = PositiveNat Nat deriving Show

instance Arbitrary AnyNat where
  arbitrary = do
    n <- arbitrary :: Gen (NonNegative Integer)
    return . AnyNat $ fromInteger (getNonNegative n)

instance Arbitrary PositiveNat where
  arbitrary = do
    n <- arbitrary :: Gen (Positive Integer)
    return . PositiveNat $ fromInteger (getPositive n)


prop_toInteger_fromInteger_identity :: NonNegative Integer -> Bool
prop_toInteger_fromInteger_identity (NonNegative n) = toInteger (fromInteger n :: Nat) == n

prop_fromInteger_toInteger_identity :: AnyNat -> Bool
prop_fromInteger_toInteger_identity (AnyNat n) = fromInteger (toInteger n) == n

-- Eq: (==)
prop_eq_reflexive :: AnyNat -> Bool
prop_eq_reflexive (AnyNat x) = x == x

prop_eq_homomorphic :: AnyNat -> AnyNat -> Bool
prop_eq_homomorphic (AnyNat x) (AnyNat y) = (x == y) == (toInteger x == toInteger y)

-- Ord: compare
prop_ord_homomorphic :: AnyNat -> AnyNat -> Bool
prop_ord_homomorphic (AnyNat x) (AnyNat y) = compare x y == compare (toInteger x) (toInteger y)

-- Enum: succ, pred
prop_succ_homomorphic :: AnyNat -> Bool
prop_succ_homomorphic (AnyNat n) = succ n == fromInteger (toInteger n + 1)

prop_pred_homomorphic :: PositiveNat -> Bool
prop_pred_homomorphic (PositiveNat n) = pred n == fromInteger (toInteger n - 1)

-- Num: (+), (-), (*), abs, signum
prop_add_homomorphic :: AnyNat -> AnyNat -> Bool
prop_add_homomorphic (AnyNat x) (AnyNat y) = x + y == fromInteger (toInteger x + toInteger y)

prop_sub_inv_add :: AnyNat -> AnyNat -> Bool
prop_sub_inv_add (AnyNat x) (AnyNat y) = (x + y) - y == x

prop_mul_homomorphic :: AnyNat -> AnyNat -> Bool
prop_mul_homomorphic (AnyNat x) (AnyNat y) = x * y == fromInteger (toInteger x * toInteger y)

prop_abs_homomorphic :: AnyNat -> Bool
prop_abs_homomorphic (AnyNat x) = abs x == fromInteger (abs (toInteger x))

prop_signum_homomorphic :: AnyNat -> Bool
prop_signum_homomorphic (AnyNat x) = signum x == fromInteger (signum (toInteger x))

prop_quotRem_homomorphic :: AnyNat -> PositiveNat -> Bool
prop_quotRem_homomorphic (AnyNat x) (PositiveNat y) =
  quotRem x y == (fromInteger q, fromInteger r)
  where
    (q, r) = quotRem (toInteger x) (toInteger y)

return []
runTests :: IO Bool
runTests = $quickCheckAll

runNatTests :: IO ()
runNatTests = do
  succeeded <- runTests

  if not succeeded
    then error "Some Numbers.Nat tests failed!"
    else return ()
