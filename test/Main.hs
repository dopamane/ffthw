module Main (main) where

import Hardware.FFT
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main = defaultMain$testGroup"Hardware.FFT"
  [testCase "addrGen"$ do
    agu (Busy (AGU 0 0 0)) (AGI False) @?= (Busy (AGU 0 1 0),AGO 0 1 0 False False)
    agu (Busy (AGU 1 0 0)) (AGI False) @?= (Busy (AGU 1 1 0),AGO 0 2 0 False False)
    agu (Busy (AGU 3 11 0)) (AGI False)@?= (Busy (AGU 3 12 0),AGO 21 29 0 False False)

  ]
