{-# LANGUAGE TemplateHaskell #-}

module Numbers.Int.Test ( runIntTests ) where

import Prelude hiding ( Int )

import Test.QuickCheck
    ( Arbitrary(arbitrary),
      quickCheckAll,
      Gen,
      NonZero(getNonZero) )
import Numbers.Int ( Int )

newtype AnyInt = AnyInt Int deriving Show
newtype NonZeroInt = NonZeroInt Int deriving Show

instance Arbitrary AnyInt where
  arbitrary = do
    n <- arbitrary :: Gen Integer
    return . AnyInt $ fromInteger n

instance Arbitrary NonZeroInt where
  arbitrary = do
    n <- arbitrary :: Gen (NonZero Integer)
    return . NonZeroInt $ fromInteger (getNonZero n)


prop_toInteger_fromInteger_identity :: Integer -> Bool
prop_toInteger_fromInteger_identity n = toInteger (fromInteger n :: Int) == n

prop_fromInteger_toInteger_identity :: AnyInt -> Bool
prop_fromInteger_toInteger_identity (AnyInt n) = fromInteger (toInteger n) == n

-- Eq: (==)
prop_eq_reflexive :: AnyInt -> Bool
prop_eq_reflexive (AnyInt x) = x == x

prop_eq_homomorphic :: AnyInt -> AnyInt -> Bool
prop_eq_homomorphic (AnyInt x) (AnyInt y) = (x == y) == (toInteger x == toInteger y)

-- Ord: compare
prop_ord_homomorphic :: AnyInt -> AnyInt -> Bool
prop_ord_homomorphic (AnyInt x) (AnyInt y) = compare x y == compare (toInteger x) (toInteger y)

-- Enum: succ, pred
prop_succ_homomorphic :: AnyInt -> Bool
prop_succ_homomorphic (AnyInt n) = succ n == fromInteger (toInteger n + 1)

prop_pred_homomorphic :: AnyInt -> Bool
prop_pred_homomorphic (AnyInt n) = pred n == fromInteger (toInteger n - 1)

-- Num: (+), (-), (*), abs, signum, negate
prop_add_homomorphic :: AnyInt -> AnyInt -> Bool
prop_add_homomorphic (AnyInt x) (AnyInt y) = x + y == fromInteger (toInteger x + toInteger y)

prop_sub_homomorphic :: AnyInt -> AnyInt -> Bool
prop_sub_homomorphic (AnyInt x) (AnyInt y) = x - y == fromInteger (toInteger x - toInteger y)

prop_mul_homomorphic :: AnyInt -> AnyInt -> Bool
prop_mul_homomorphic (AnyInt x) (AnyInt y) = x * y == fromInteger (toInteger x * toInteger y)

prop_abs_homomorphic :: AnyInt -> Bool
prop_abs_homomorphic (AnyInt x) = abs x == fromInteger (abs (toInteger x))

prop_signum_homomorphic :: AnyInt -> Bool
prop_signum_homomorphic (AnyInt x) = signum x == fromInteger (signum (toInteger x))

prop_negate_homomorphic :: AnyInt -> Bool
prop_negate_homomorphic (AnyInt x) = negate x == fromInteger (negate (toInteger x))

prop_negate_involution :: AnyInt -> Bool
prop_negate_involution (AnyInt x) = negate (negate x) == x

prop_quotRem_homomorphic :: AnyInt -> NonZeroInt -> Bool
prop_quotRem_homomorphic (AnyInt x) (NonZeroInt y) =
  quotRem x y == (fromInteger q, fromInteger r)
  where
    (q, r) = quotRem (toInteger x) (toInteger y)

return []
runTests :: IO Bool
runTests = $quickCheckAll

runIntTests :: IO ()
runIntTests = do
  succeeded <- runTests

  if not succeeded
    then error "Some Numbers.Int tests failed!"
    else return ()
