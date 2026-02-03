module Numbers.Nat.Bench ( runNatBenchmarks ) where

import Criterion.Main ( defaultMain, bench, bgroup, whnf )
import Numbers.Nat ( Nat )
import Data.Bits ( Bits(xor, shiftR) )
import Data.Word ( Word64 )

smallNats :: [Nat]
smallNats = map fromInteger [0..100]

mediumNats :: [Nat]
mediumNats = map fromInteger [0..1000]

-- 1000 Pseudorandom 64-bit integers
largeNats :: [Nat]
largeNats = map (fromInteger . toInteger . splitMix64) [0..999]
  where
    splitMix64 :: Word64 -> Word64
    splitMix64 x = d
      where
        a = x + 0x9e3779b97f4a7c15
        b = (a `xor` (a `shiftR` 30)) * 0xbf58476d1ce4e5b9
        c = (b `xor` (b `shiftR` 27)) * 0x94d049bb133111eb
        d =  c `xor` (c `shiftR` 31)

smallPairs :: [(Nat, Nat)]
smallPairs = [(x, y) | x <- take 10 smallNats, y <- take 10 smallNats]

mediumPairs :: [(Nat, Nat)]
mediumPairs = [(x, y) | x <- take 20 mediumNats, y <- take 20 (filter (/= 0) mediumNats)]

largePairs :: [(Nat, Nat)]
largePairs = [(x, y) | x <- take 30 largeNats, y <- take 30 (filter (/= 0) largeNats)]

-- Benchmark functions
benchAdd :: [(Nat, Nat)] -> Nat
benchAdd = foldl' (\acc (x, y) -> acc + x + y) (fromInteger 0)

benchMul :: [(Nat, Nat)] -> Nat
benchMul = foldl' (\acc (x, y) -> acc + x * y) (fromInteger 0)

benchAddSub :: [(Nat, Nat)] -> Nat
benchAddSub = foldl' (\acc (x, y) -> acc + (x + y) - y) (fromInteger 0)

-- TODO: benchmark division

runNatBenchmarks :: IO ()
runNatBenchmarks = defaultMain
  [ testGroup "Addition (+)" benchAdd
  , testGroup "Multiplication (*)" benchMul
  , testGroup "Addition (+) and Subtraction (-)" benchAddSub
  ]
  where
      testGroup name fn = bgroup name
        [ bench "small"  $ whnf fn smallPairs
        , bench "medium" $ whnf fn mediumPairs
        , bench "large" $ whnf fn largePairs
        ]
