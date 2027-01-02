{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.FFT (fft,AGS(..),AGU(..),AGI(..),AGO(..),agu) where

import Clash.Prelude
import Data.Complex
import Data.Int

fft :: HiddenClockResetEnable dom => Signal dom (Maybe (Complex Int16))
  -> Signal dom (Maybe (Complex Int16))
fft = undefined
  where
    ago=mealy agu undefined undefined
    bank0=bank undefined
    bank1=bank undefined
    bs =bfu ts undefined undefined
    ts = twiddle undefined

data Bank=B0|B1 deriving(Eq,Generic,NFDataX,Show)
data AGS=Idle|Load(Index 32)|Busy AGU|Write(Index 32)Bank deriving (Eq,Generic,NFDataX,Show)
data AGU=AGU{lvl::Index 5,idx::Index 16,mask::BitVector 4}
  deriving(Eq,Generic,NFDataX,Show)
data AGI=AGI{start::Bool} deriving (Eq,Generic,NFDataX,Show)
data AGO=AGO{aaddr::BitVector 5,baddr::BitVector 5,taddr::BitVector 4,done::Bool
  ,wmem::Bool}
  deriving(Eq,Generic,NFDataX,Show)

agu :: AGS -> AGI -> (AGS,AGO)
agu Idle AGI{start=False} = (Idle,AGO 0 0 0 True False)
agu Idle AGI{start=True}  = (Busy AGU{lvl=0,idx=0,mask=0},AGO 0 0 0 True False)
agu (Busy s) _
  | idx s/=maxBound=(Busy s{idx=idx s+1},AGO a b t False False)
  | lvl s/=maxBound=
    (Busy s{lvl=lvl s+1,idx=0,mask=1+>>.mask s},AGO a b t False False)
  | otherwise=(Idle,AGO a b t False False)
  where
    j=bitCoerce (resize (idx s)::Index 32)
    a=v2bv$rotateLeft (bv2v$2*j) (lvl s)
    b=v2bv$rotateLeft (bv2v$2*j+1) (lvl s)
    t=mask s.&.bitCoerce (idx s)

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
    d=ext.imagPart<$>y
    ext=unpack.signExtend.pack

chop :: Signal dom (Complex Int32) -> Signal dom (Complex Int16)
chop c=(:+)<$>fmap (repack.realPart) c<*>fmap (repack.imagPart) c
  where repack=unpack . slice d30 d15 . pack

neg :: Signal dom (Complex Int16) -> Signal dom (Complex Int16)
neg c = (:+)<$>fmap(negate.realPart)c<*>fmap(negate.imagPart)c

bank :: HiddenClockResetEnable dom
  => Signal dom (Index 32,Maybe (Complex Int16))
  -> Signal dom (Complex Int16)
bank i = blockRam (replicate d32$0:+0) (fst<$>i) (wr<$>i)
  where wr (a,wM) = (,) a <$> wM

twiddle = undefined
