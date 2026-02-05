module Main ( main ) where

import Numbers.Nat.Test ( runNatTests )
import Numbers.Int.Test ( runIntTests )

main :: IO ()
main = do
  putStrLn "Running test suite for numbers-hs"
  runNatTests
  runIntTests
  putStrLn "All tests completed!"
