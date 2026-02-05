module Numbers.Int ( Int () ) where

import Prelude hiding ( Int )

import Numbers.Nat ( Nat )
import Data.Ratio ( (%) )

data Int = Int { pos :: Nat, neg :: Nat }

instance Eq Int where
  x == y = (compare x y == EQ)

instance Ord Int where
  compare n m = compare (pos n + neg m) (neg n + pos m)

instance Enum Int where
  succ (Int p n) = Int (succ p) n
  pred (Int p n) = Int p (succ n)
  toEnum = fromInteger . toInteger
  fromEnum = fromInteger . toInteger

instance Num Int where
  n + m = Int (pos n + pos m) (neg n + neg m)
  n - m = Int (pos n + neg m) (neg n + pos m)
  negate (Int p n) = Int n p

  n * m = Int
    (pos n * pos m + neg n * neg m)
    (pos n * neg m + neg n * pos m)

  abs n = if pos n >= neg n then n else negate n

  signum n = case compare (pos n) (neg n) of
    GT -> Int 1 0
    LT -> Int 0 1
    EQ -> Int 0 0

  fromInteger n
    | n >= 0    = Int (fromInteger n) 0
    | otherwise = Int 0 (fromInteger (negate n))

instance Real Int where
  toRational n = (toInteger n) % 1

instance Integral Int where
  quotRem n m
    | mCmp0 == EQ = error "Division by zero"
    | mCmp0 == LT = let (q, r) = quotRem n (negate m) in (negate q, r)
    | n < 0       = let (q, r) = quotRem (negate n) m in (negate q, negate r)
    | otherwise   = let (q, r) = quotRem (pos n - neg n) (pos m - neg m) in (Int q 0, Int r 0)
    where
      mCmp0 = compare m 0

  toInteger (Int p n) = toInteger p - toInteger n

instance Show Int where
  show n = "Int [" ++ intPart ++ "]"
    where
      intPart
        | neg n > pos n = "-" ++ (show . toInteger $ neg n - pos n)
        | otherwise     = show . toInteger $ pos n - neg n
