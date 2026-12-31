{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.FFT () where

import Clash.Prelude
import Data.Complex
import Data.Int

data AGS=Idle|Busy deriving (Eq,Generic,NFDataX,Show)
data AGU=AGU{ags::AGS,lvl::Index 5,idx::Index 16,tMask::BitVector 4}
  deriving(Eq,Generic,NFDataX,Show)
data AGI=AGI{start::Bool} deriving (Eq,Generic,NFDataX,Show)
data AGO=AGO{aAddr::BitVector 5,bAddr::BitVector 5,tAddr::BitVector 4}
  deriving(Eq,Generic,NFDataX,Show)

aguT :: AGU -> AGI -> (AGU,AGO)
aguT s@AGU{ags=Idle} AGI{start=False} = (s,AGO 0 0 0)
aguT s@AGU{ags=Idle} AGI{start=True}  = (s{ags=Busy},AGO 0 0 0)
aguT AGU{ags=Busy} _ = undefined

dataAddr :: (Bits a, Num a)=> a -> (a,a)
dataAddr j = (rotateL (j*2) 5,rotateL (j*2+1) 5)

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

-- | (a+bi)*(c+di)=(ac-bd)+(ad+bc)i
mult :: HiddenClockResetEnable dom=>Signal dom (Complex Int16)
  -> Signal dom (Complex Int16) -> Signal dom (Complex Int32)
mult x y=register(0:+0)$register(0:+0)$(:+)<$>register 0 (ac-bd)<*>register 0 (ad+bc)
  where
    ac=register 0$ a*c
    bd=register 0$ b*d
    ad=register 0$ a*d
    bc=register 0$ b*c
    a=ext.realPart<$>x
    b=ext.imagPart<$>x
    c=ext.realPart<$>y
    d=ext.realPart<$>y
    ext=unpack.signExtend.pack

chop :: Signal dom (Complex Int32) -> Signal dom (Complex Int16)
chop c=(:+)<$>fmap (repack.realPart) c<*>fmap (repack.imagPart) c
  where repack=unpack . slice d30 d15 . pack

neg :: Signal dom (Complex Int16) -> Signal dom (Complex Int16)
neg c = (:+)<$>fmap(negate.realPart)c<*>fmap(negate.imagPart)c
