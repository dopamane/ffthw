{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.FFT () where

import Clash.Prelude
import Data.Complex
import Data.Int

-- | butterfly 5 cycle: twiddle,a,b
bfu :: HiddenClockResetEnable dom => Signal dom (Complex Int16) -> Signal dom (Complex Int16)
  -> Signal dom (Complex Int16) -> Signal dom (Complex Int16, Complex Int16)
bfu w a b = (,) <$> adder a' b' <*> adder a' (neg b')
  where
    a'=register (0:+0)$register (0:+0)$register (0:+0)$register (0:+0) a
    b'=chop$mult b w

adder :: HiddenClockResetEnable dom => Signal dom (Complex Int16)
  -> Signal dom (Complex Int16) -> Signal dom (Complex Int16)
adder x y =register(0:+0)$(:+)<$>r<*>i
  where
    r = fmap realPart x + fmap realPart y
    i = fmap imagPart x + fmap imagPart y

mult :: Signal dom (Complex Int16) -> Signal dom (Complex Int16) -> Signal dom (Complex Int32)
mult = undefined

chop :: Signal dom (Complex Int32) -> Signal dom (Complex Int16)
chop= undefined

neg :: Signal dom (Complex Int16) -> Signal dom (Complex Int16)
neg = undefined
