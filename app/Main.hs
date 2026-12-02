{-# LANGUAGE Strict #-}
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket_)
import Control.Monad (unless)
import Data.Bits (testBit, unsafeShiftR, (.&.))
import Data.Word (Word64)
import Foreign.C.String (CWString)
import Foreign.C.Types (CInt(..), CWchar)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeElemOff)
import GHC.Clock (getMonotonicTimeNSec)
import Game
import Scene

foreign import ccall unsafe "window_open" open :: IO CInt
foreign import ccall unsafe "window_close" close :: IO ()
foreign import ccall unsafe "window_input" poll :: IO CInt
foreign import ccall unsafe "window_present" present :: IO ()
foreign import ccall unsafe "sound_frame" soundFrame :: CInt -> CInt -> IO ()
foreign import ccall unsafe "shape_box" box :: CInt -> CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "shape_oval" oval :: CInt -> CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "shape_tri" tri :: CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "shape_sprite" sprite :: CInt -> CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall unsafe "shape_text" label :: CInt -> CInt -> CInt -> CInt -> CWString -> IO ()

pokeWString :: Ptr CWchar -> String -> IO ()
pokeWString buf = go 0
  where
    go idx [] = pokeElemOff buf idx 0
    go idx (ch:rest)
      | idx >= 125 = pokeElemOff buf idx 0
      | cp < 0x10000 = pokeElemOff buf idx (fromIntegral cp) >> go (idx+1) rest
      | otherwise = do
          let u = cp - 0x10000
          pokeElemOff buf idx (fromIntegral (0xD800 + unsafeShiftR u 10))
          pokeElemOff buf (idx+1) (fromIntegral (0xDC00 + (u .&. 0x3FF)))
          go (idx+2) rest
      where cp = fromEnum ch

{-# INLINE draw #-}
draw :: Ptr CWchar -> Shape -> IO ()
draw wbuf shape = case shape of
  Box c x y w h -> box (n c) (n x) (n y) (n w) (n h)
  Sprite art x y w h -> sprite (n (fromEnum art)) (n x) (n y) (n w) (n h)
  Oval c x y w h -> oval (n c) (n x) (n y) (n w) (n h)
  Tri c (P x y) (P u v) (P a b) -> tri (n c) (n x) (n y) (n u) (n v) (n a) (n b)
  Label c x y h s -> pokeWString wbuf s >> label (n c) (n x) (n y) (n h) wbuf
  where {-# INLINE n #-}; n = fromIntegral

decode :: CInt -> Input
decode bits = Input (key 1 - key 0) (key 3 - key 2) (on 4) (on 5) (on 6) (on 7) (on 8) (on 10) pick
  where on = testBit bits
        key = fromEnum . on
        pick | on 11 = Just Repair
             | on 12 = Just PearlCharm
             | on 13 = Just Reactor
             | otherwise = Nothing

loop :: Ptr CWchar -> Word64 -> Game -> IO ()
loop wbuf target g = do
  bits <- poll
  unless (bits < 0) $ do
    let next = step (decode bits) g
        track = case phase next of
          Title -> 0
          Playing | caution (tick next) -> 2
                  | tick next >= bossTime -> 3
                  | otherwise -> 1
          Clear -> 4
          Port -> 4
          Lost -> 5
          Paused -> 6
        cues = if tick next /= tick g then fromIntegral (cueBits next) else 0
    soundFrame track cues
    renderScene (draw wbuf) next
    present
    now <- getMonotonicTimeNSec
    let deadline = target + 16666667
    if now < deadline
      then threadDelay (fromIntegral ((deadline-now) `div` 1000)) >> loop wbuf deadline next
      else loop wbuf (if now-deadline > 100000000 then now else deadline) next

main :: IO ()
main = bracket_ acquire close (allocaArray 128 $ \wbuf -> getMonotonicTimeNSec >>= flip (loop wbuf) initial)
  where acquire = open >>= \ok -> unless (ok /= 0) (ioError (userError "Window creation failed"))
