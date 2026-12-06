{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE Strict #-}
{-# LANGUAGE UnboxedTuples #-}
module Pellet
  ( Point(..), px, py, add, near, Pattern(..), Pellet(..)
  , pelletScale, emit, pelletAt, pelletStyle
  , Pellets, emptyPellets, pelletsFromList, pelletsToList, pelletsNull, pelletsLength
  , Volley(..), pushPellet, runVolley, movePellets, stepPellets
  , anyPelletNear, countPelletsNear, pelletsToStars, clearPelletsNear, clearPelletsAtPoints, forPellets_
  ) where

import Control.Monad ((>=>))
import Data.Array.Byte (ByteArray(..))
import Data.Bits (unsafeShiftL, unsafeShiftR, (.&.), (.|.))
import GHC.Exts
  ( Int(..), MutableByteArray#, indexWord64Array#, newByteArray#
  , resizeMutableByteArray#, shrinkMutableByteArray#, sizeofByteArray#
  , uncheckedIShiftRA#, unsafeFreezeByteArray#, writeWord64Array# )
import GHC.ST (ST(..), runST)
import GHC.Word (Word64(..))

data Point = P !Int !Int deriving (Eq, Ord, Show)

{-# INLINE px #-}
px :: Point -> Int
px (P x _) = x

{-# INLINE py #-}
py :: Point -> Int
py (P _ y) = y

{-# INLINE add #-}
add :: Point -> Point -> Point
add (P x y) (P u v) = P (x+u) (y+v)

{-# INLINE near #-}
near :: Int -> Point -> Point -> Bool
near r (P x y) (P u v) = let dx = x-u; dy = y-v in dx*dx + dy*dy <= r*r

data Pattern = Needle | Pearl | Ember deriving (Eq, Enum, Show)

-- Subpixel bullet packed into one 64-bit machine word:
--   bits  0.. 1 ( 2b): Pattern (0..2)
--   bits  2..13 (12b): vx + 2048   (subpixel velocity)
--   bits 14..25 (12b): vy + 2048   (subpixel velocity)
--   bits 26..44 (19b): qx + 262144 (subpixel x, 1px = 256)
--   bits 45..63 (19b): qy + 262144 (subpixel y, 1px = 256)
newtype Pellet = Pellet Word64 deriving (Eq, Show)

pelletScale :: Int
pelletScale = 256

{-# INLINE clampBias #-}
clampBias :: Int -> Int -> Int -> Word64
clampBias lo hi v | v < lo = 0 | v > hi = fromIntegral (hi-lo) | otherwise = fromIntegral (v-lo)

{-# INLINE emit #-}
emit :: Pattern -> Point -> Double -> Double -> Pellet
emit style (P x y) velocity angle = Pellet $
      fromIntegral (fromEnum style)
  .|. (clampBias (-2048) 2047 (comp cos) `unsafeShiftL` 2)
  .|. (clampBias (-2048) 2047 (comp sin) `unsafeShiftL` 14)
  .|. (clampBias (-262144) 262143 (x*pelletScale) `unsafeShiftL` 26)
  .|. (clampBias (-262144) 262143 (y*pelletScale) `unsafeShiftL` 45)
  where comp trig = round (fromIntegral pelletScale * velocity * trig angle)

{-# INLINE pelletAt #-}
pelletAt :: Pellet -> Point
pelletAt (Pellet w) = P (fromIntegral ((w `unsafeShiftR` 34) .&. 0x7FF) - 1024)
                        (fromIntegral (w `unsafeShiftR` 53) - 1024)

{-# INLINE pelletStyle #-}
pelletStyle :: Pellet -> Pattern
pelletStyle (Pellet w) = case w .&. 3 of { 0 -> Needle; 1 -> Pearl; _ -> Ember }

-- Contiguous unboxed array of 64-bit packed bullets (8 bytes/bullet, 0 GC pointers).
newtype Pellets = Pellets ByteArray deriving (Eq, Show)

emptyPellets :: Pellets
emptyPellets = runST $ ST $ \s0 -> case newByteArray# 0# s0 of
  (# s1, mba# #) -> case unsafeFreezeByteArray# mba# s1 of
    (# s2, ba# #) -> (# s2, Pellets (ByteArray ba#) #)

{-# INLINE pelletsLength #-}
pelletsLength :: Pellets -> Int
pelletsLength (Pellets (ByteArray ba#)) = I# (uncheckedIShiftRA# (sizeofByteArray# ba#) 3#)

{-# INLINE pelletsNull #-}
pelletsNull :: Pellets -> Bool
pelletsNull ps = pelletsLength ps == 0

{-# INLINE indexPellet #-}
indexPellet :: Pellets -> Int -> Pellet
indexPellet (Pellets (ByteArray ba#)) (I# i#) = Pellet (W64# (indexWord64Array# ba# i#))

data Buf s = Buf (MutableByteArray# s) !Int !Int

newtype Volley = Volley { emitInto :: forall s. Buf s -> ST s (Buf s) }
instance Semigroup Volley where {-# INLINE (<>) #-}; Volley a <> Volley b = Volley (a >=> b)
instance Monoid Volley where {-# INLINE mempty #-}; mempty = Volley pure

{-# INLINE pushPellet #-}
pushPellet :: Pellet -> Volley
pushPellet (Pellet (W64# w#)) = Volley $ \(Buf mba# len@(I# len#) cap) -> ST $ \s0 ->
  if len < cap
    then case writeWord64Array# mba# len# w# s0 of s1 -> (# s1, Buf mba# (len+1) cap #)
    else let newCap = max 32 (cap*2); !(I# newBytes#) = newCap `unsafeShiftL` 3
         in case resizeMutableByteArray# mba# newBytes# s0 of
              (# s1, mba2# #) -> case writeWord64Array# mba2# len# w# s1 of
                s2 -> (# s2, Buf mba2# (len+1) newCap #)

stepPellets :: Pellets -> Volley -> Pellets
stepPellets old@(Pellets (ByteArray oldBa#)) (Volley emitNew) = runST $ do
  let oldLen = pelletsLength old; initCap = oldLen + 64; !(I# initBytes#) = initCap `unsafeShiftL` 3
  buf0 <- ST $ \s0 -> case newByteArray# initBytes# s0 of
    (# s1, mba# #) -> stepLoop oldBa# mba# 0 oldLen 0 initCap s1
  Buf mbaFinal# finalLen _ <- emitNew buf0
  if finalLen == 0 then pure emptyPellets else ST $ \s0 ->
    let !(I# finalBytes#) = finalLen `unsafeShiftL` 3
    in case shrinkMutableByteArray# mbaFinal# finalBytes# s0 of
         s1 -> case unsafeFreezeByteArray# mbaFinal# s1 of
           (# s2, ba# #) -> (# s2, Pellets (ByteArray ba#) #)
  where
    stepLoop src# dst# i@(I# i#) n wIdx@(I# w#) cap s0
      | i >= n = (# s0, Buf dst# wIdx cap #)
      | otherwise =
          let w    = W64# (indexWord64Array# src# i#)
              vxB  = fromIntegral ((w `unsafeShiftR` 2) .&. 0xFFF) :: Int
              vyB  = fromIntegral ((w `unsafeShiftR` 14) .&. 0xFFF) :: Int
              qxB' = fromIntegral ((w `unsafeShiftR` 26) .&. 0x7FFFF) + vxB - 2048
              qyB' = fromIntegral (w `unsafeShiftR` 45) + vyB - 2048
              pxB  = qxB' `unsafeShiftR` 8; pyB = qyB' `unsafeShiftR` 8
          in if pxB >= 1019 && pxB <= 1749 && pyB >= 1060 && pyB <= 1395
               then let !(W64# wNext#) = (w .&. 0x3FFFFFF)
                          .|. (fromIntegral qxB' `unsafeShiftL` 26)
                          .|. (fromIntegral qyB' `unsafeShiftL` 45)
                    in case writeWord64Array# dst# w# wNext# s0 of
                         s1 -> stepLoop src# dst# (i+1) n (wIdx+1) cap s1
               else stepLoop src# dst# (i+1) n wIdx cap s0

runVolley :: Volley -> Pellets
runVolley = stepPellets emptyPellets

movePellets :: Pellets -> Pellets
movePellets ps | pelletsNull ps = emptyPellets | otherwise = stepPellets ps mempty

pelletsFromList :: [Pellet] -> Pellets
pelletsFromList [] = emptyPellets
pelletsFromList ps = runVolley (foldMap pushPellet ps)

pelletsToList :: Pellets -> [Pellet]
pelletsToList ps = go 0
  where n = pelletsLength ps; go i | i >= n = [] | otherwise = indexPellet ps i : go (i+1)

{-# INLINE anyPelletNear #-}
anyPelletNear :: Int -> Point -> Pellets -> Bool
anyPelletNear r (P ux uy) ps = go 0
  where
    n = pelletsLength ps; r2 = r*r
    go i | i >= n = False
         | otherwise = let P bx by = pelletAt (indexPellet ps i); dx = bx-ux; dy = by-uy
                       in (dx*dx + dy*dy <= r2) || go (i+1)

{-# INLINE countPelletsNear #-}
countPelletsNear :: Int -> Point -> Pellets -> Int
countPelletsNear r (P ux uy) ps = go 0 0
  where
    n = pelletsLength ps; r2 = r*r
    go i acc | i >= n = acc
             | otherwise =
                 let P bx by = pelletAt (indexPellet ps i); dx = bx-ux; dy = by-uy
                     hit = if dx*dx + dy*dy <= r2 then 1 else 0
                 in go (i+1) (acc + hit)

-- Convert cancelled bullets into up to maxStars evenly sampled star positions.
pelletsToStars :: Int -> [Point] -> Pellets -> [Point]
pelletsToStars maxStars existing ps
  | n == 0 || maxStars <= 0 = existing
  | otherwise = go 0 existing
  where
    n = pelletsLength ps
    stride = max 1 ((n + maxStars - 1) `div` maxStars)
    go i acc | i >= n = acc
             | otherwise = go (i + stride) (pelletAt (indexPellet ps i) : acc)

-- Clear bullets inside a blast/shield radius and return (remaining, cancelledStars, countCleared).
clearPelletsNear :: Int -> Point -> Pellets -> (Pellets, [Point], Int)
clearPelletsNear r center ps@(Pellets (ByteArray src#))
  | n == 0 = (emptyPellets, [], 0)
  | otherwise = runST $ do
      let !(I# bytes#) = n `unsafeShiftL` 3
      ST $ \s0 -> case newByteArray# bytes# s0 of
        (# s1, dst# #) ->
          let loop i@(I# i#) wIdx@(I# w#) stars cleared st0
                | i >= n =
                    if wIdx == 0
                      then (# st0, (emptyPellets, stars, cleared) #)
                      else let !(I# finalBytes#) = wIdx `unsafeShiftL` 3
                           in case shrinkMutableByteArray# dst# finalBytes# st0 of
                                st1 -> case unsafeFreezeByteArray# dst# st1 of
                                  (# st2, ba# #) -> (# st2, (Pellets (ByteArray ba#), stars, cleared) #)
                | otherwise =
                    let raw = indexWord64Array# src# i#
                        bp  = pelletAt (Pellet (W64# raw))
                    in if near r center bp
                         then let stars' = if cleared < 48 then bp : stars else stars
                              in loop (i+1) wIdx stars' (cleared+1) st0
                         else case writeWord64Array# dst# w# raw st0 of
                                st1 -> loop (i+1) (wIdx+1) stars cleared st1
          in loop 0 0 [] 0 s1
  where n = pelletsLength ps

-- Erase enemy bullets intercepted by guardian bit positions.
clearPelletsAtPoints :: Int -> [Point] -> Pellets -> (Pellets, [Point], Int)
clearPelletsAtPoints _ [] ps = (ps, [], 0)
clearPelletsAtPoints r pts ps@(Pellets (ByteArray src#))
  | n == 0 = (emptyPellets, [], 0)
  | otherwise = runST $ do
      let !(I# bytes#) = n `unsafeShiftL` 3
      ST $ \s0 -> case newByteArray# bytes# s0 of
        (# s1, dst# #) ->
          let loop i@(I# i#) wIdx@(I# w#) sparks cleared st0
                | i >= n =
                    if cleared == 0
                      then (# st0, (ps, [], 0) #)
                      else if wIdx == 0
                        then (# st0, (emptyPellets, sparks, cleared) #)
                        else let !(I# finalBytes#) = wIdx `unsafeShiftL` 3
                             in case shrinkMutableByteArray# dst# finalBytes# st0 of
                                  st1 -> case unsafeFreezeByteArray# dst# st1 of
                                    (# st2, ba# #) -> (# st2, (Pellets (ByteArray ba#), sparks, cleared) #)
                | otherwise =
                    let raw = indexWord64Array# src# i#
                        bp  = pelletAt (Pellet (W64# raw))
                    in if any (near r bp) pts
                         then let sp' = if cleared < 12 then bp : sparks else sparks
                              in loop (i+1) wIdx sp' (cleared+1) st0
                         else case writeWord64Array# dst# w# raw st0 of
                                st1 -> loop (i+1) (wIdx+1) sparks cleared st1
          in loop 0 0 [] 0 s1
  where n = pelletsLength ps

{-# INLINE forPellets_ #-}
forPellets_ :: Applicative f => Pellets -> (Pellet -> f ()) -> f ()
forPellets_ ps k = go 0
  where n = pelletsLength ps; go i | i >= n = pure () | otherwise = k (indexPellet ps i) *> go (i+1)
