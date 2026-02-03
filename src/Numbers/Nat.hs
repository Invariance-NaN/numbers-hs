module Numbers.Nat (
  Nat (),
) where

import Data.Ratio ( (%) )
import Data.Bifunctor ( first )

-- Little-endian binary strings
-- Note that this representation is ambiguous, becuase there can be trailing `SZ`s (i.e. leading zeroes).
data Nat = Z | SZ Nat | SO Nat

negativeNatError :: a
negativeNatError = error "Negative `Nat`"

fromNat :: Num t => Nat -> t
fromNat Z = 0
fromNat (SZ x) = 2 * fromNat x
fromNat (SO x) = 2 * fromNat x + 1

toNat :: Integral t => t -> Nat
toNat n
  | n < 0 = error "Negative integer cannot be converted to Nat"
  | otherwise = go n
  where
    go 0 = Z
    go m
      | even m    = SZ (go (m `div` 2))
      | otherwise = SO (go (m `div` 2))

instance Eq Nat where
  x == y = (compare x y == EQ)

instance Ord Nat where
  compare a b = case (a, b) of
    (Z, Z) -> EQ
    (Z, SO _) -> LT
    (SO _, Z) -> GT

    (Z, SZ y) -> compare Z y
    (SZ x, Z) -> compare x Z
    (SO x, SO y) -> compare x y
    (SZ x, SZ y) -> compare x y

    (SZ x, SO y) -> fallback (compare x y) LT
    (SO x, SZ y) -> fallback (compare x y) GT
    where
      fallback EQ o' = o'
      fallback o _ = o

instance Enum Nat where
  succ Z = SO Z
  succ (SZ n) = SO n
  succ (SO n) = SZ (succ n)

  pred Z = negativeNatError
  pred (SZ n) = SO (pred n)
  pred (SO n) = SZ n

  toEnum = toNat
  fromEnum = fromNat

instance Num Nat where
  Z + y = y
  x + Z = x
  (SZ x) + (SZ y) = SZ (x + y)
  (SZ x) + (SO y) = SO (x + y)
  (SO x) + (SZ y) = SO (x + y)
  (SO x) + (SO y) = SZ (succ (x + y))

  x - Z = x
  Z - _ = negativeNatError
  (SZ x) - (SZ y) = SZ (x - y)
  (SO x) - (SO y) = SZ (x - y)
  (SO x) - (SZ y) = SO (x - y)
  (SZ x) - (SO y) = SO (pred (x - y))

  negate Z = Z
  negate (SZ x) = negate x -- TODO: Just `negativeNatError` if numbers are always normalized.
  negate (SO _) = negativeNatError

  Z * _ = Z
  _ * Z = Z
  (SZ x) * y = SZ (x * y)
  (SO x) * y = y + (SZ (x * y))

  abs n = n

  signum Z = Z
  signum (SZ x) = signum x -- TODO: Just `SO Z` if numbers are always normalized.
  signum (SO _) = SO Z

  fromInteger = toNat

instance Real Nat where
  toRational n = toInteger n % 1

instance Integral Nat where
  -- TODO: improve the division algorithm
  quotRem _ Z = error "Division by zero"
  quotRem n m
    | n < m = (Z, n)
    | otherwise = first succ $ quotRem (n - m) m

  toInteger = fromNat

instance Show Nat where
  show x = "Nat [" ++ show (toInteger x) ++ "]"
