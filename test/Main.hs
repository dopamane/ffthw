module Main (main) where

import Hardware.FFT
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main = defaultMain$testGroup"Hardware.FFT"
  [testCase "addrGen"$ do
    aguT (AGU Busy 0 0 0) (AGI False) @?= (AGU Busy 0 1 0,AGO 0 1 0 False False)
    aguT (AGU Busy 1 0 0) (AGI False) @?= (AGU Busy 1 1 0,AGO 0 2 0 False False)
    aguT (AGU Busy 3 11 0) (AGI False)@?= (AGU Busy 3 12 0,AGO 21 29 0 False False)

  ]
