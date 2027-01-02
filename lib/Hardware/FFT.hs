{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Hardware.FFT (fft,AGS(..),AGU(..),AGI(..),AGO(..),aguT) where

import Clash.Prelude
import Data.Complex
import Data.Int

fft :: HiddenClockResetEnable dom => Signal dom (Maybe (Complex Int16))
  -> Signal dom (Maybe (Complex Int16))
fft = undefined
  where
    ago=mealy aguT undefined undefined
    bank0=bank undefined undefined
    bank1=bank undefined undefined
    bfly=bfu twiddle undefined undefined
    twiddle = undefined

data AGS=Idle|Busy deriving (Eq,Generic,NFDataX,Show)
data AGU=AGU{ags::AGS,lvl::Index 5,idx::Index 16,mask::BitVector 4}
  deriving(Eq,Generic,NFDataX,Show)
data AGI=AGI{start::Bool} deriving (Eq,Generic,NFDataX,Show)
data AGO=AGO{aaddr::BitVector 5,baddr::BitVector 5,taddr::BitVector 4,done::Bool
  ,wmem::Bool}
  deriving(Eq,Generic,NFDataX,Show)

aguT :: AGU -> AGI -> (AGU,AGO)
aguT s@AGU{ags=Idle} AGI{start=False} = (s,AGO 0 0 0 True False)
aguT s@AGU{ags=Idle} AGI{start=True}  = (s{ags=Busy,lvl=0,idx=0,mask=0},AGO 0 0 0 True False)
aguT s@AGU{ags=Busy} _
  | idx s/=maxBound=(s{idx=idx s+1},AGO a b t False False)
  | lvl s/=maxBound=
    (s{lvl=lvl s+1,idx=0,mask=1+>>.mask s},AGO a b t False False)
  | otherwise=(s{ags=Idle},AGO a b t False False)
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

mem2 :: HiddenClockResetEnable dom
  => Signal dom (Index 32) -- ^ A read
  -> Signal dom (Index 32) -- ^ B read
  -> Signal dom (Maybe (Index 32,BitVector 16)) -- ^ write
  -> Signal dom (BitVector 16,BitVector 16)
mem2 aadr badr wrM = (,)<$>mem aadr wrM<*>mem badr wrM
  where mem = blockRam (replicate d32 0)

-- | (A,B)
bank :: HiddenClockResetEnable dom
  => Signal dom (Index 32,Index 32)
  -> Signal dom (Maybe (Complex Int16, Complex Int16))
  -> Signal dom (Complex Int16,Complex Int16)
bank addrs wrM =(,)<$>a<*>b
  where
    (aadr,badr)=(fst<$>addrs,snd<$>addrs)
    a = (:+)<$>fmap(unpack.fst)real<*>fmap(unpack.fst)imag
    b = (:+)<$>fmap(unpack.snd)real<*>fmap(unpack.snd)imag
    real = mem2 aadr badr $ (<|>) <$> wrRealAM <*> register Nothing wrRealBM
    imag = mem2 aadr badr $ (<|>) <$> wrImagAM <*> register Nothing wrImagBM
    wrRealAM = zipAddr <$> aadr <*> (fmap.fmap) (pack.realPart.fst) wrM
    wrRealBM = zipAddr <$> badr <*> (fmap.fmap) (pack.realPart.snd) wrM
    wrImagAM = zipAddr <$> aadr <*> (fmap.fmap) (pack.imagPart.fst) wrM
    wrImagBM = zipAddr <$> badr <*> (fmap.fmap) (pack.imagPart.snd) wrM

zipAddr :: Index 32 -> Maybe (BitVector 16) -> Maybe (Index 32, BitVector 16)
zipAddr adr wrM = (,) adr <$> wrM
