module Main ( main ) where

import Numbers.Nat.Test ( runNatTests )

main :: IO ()
main = do
  putStrLn "Running test suite for numbers-hs"
  runNatTests
  putStrLn "All tests completed!"
