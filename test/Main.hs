module Main (main) where

import Hardware.FFT
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main = defaultMain$testGroup"Hardware.FFT"[]
