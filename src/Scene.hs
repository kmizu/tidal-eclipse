{-# LANGUAGE Strict #-}
module Scene (Shape(..), Art(..), renderScene, scene) where

import Control.Monad (when)
import Data.Foldable (traverse_)
import Game
import Campaign

type Color = Int
data Art = Ace | Regent | Lancer | Minefish | Shrimp | Nautilus | Mantis | Medusa
         | IronCrab | Eel | Narwhal | Lionfish | Shogun deriving (Eq, Enum, Show)

flagArt :: Int -> Art
flagArt n = if n == 1 then Regent else toEnum (fromEnum Shrimp + n-2)
data Shape = Box Color Int Int Int Int | Oval Color Int Int Int Int
           | Tri Color Point Point Point | Label Color Int Int Int String
           | Sprite Art Int Int Int Int deriving (Eq, Show)

ink, deep, sea, foam, melon, gold, coral, cream, plum :: Color
ink = 0x142436
deep = 0x193853
sea = 0x276678
foam = 0x91ddcf
melon = 0x50c59e
gold = 0xffcb64
coral = 0xf47968
cream = 0xfff3ce
plum = 0x993e60

-- Shift local sprite coordinates directly into the downstream consumer.
{-# INLINE place #-}
place :: Point -> (Shape -> f ()) -> (Shape -> f ())
place d@(P u v) out shp = case shp of
  Box c x y w h -> out (Box c (x+u) (y+v) w h)
  Oval c x y w h -> out (Oval c (x+u) (y+v) w h)
  Tri c a b e -> out (Tri c (add a d) (add b d) (add e d))
  Sprite art x y w h -> out (Sprite art (x+u) (y+v) w h)
  Label c x y h s -> out (Label c (x+u) (y+v) h s)

{-# INLINE loopRange #-}
loopRange :: Applicative f => Int -> Int -> (Int -> f ()) -> f ()
loopRange lo hi body = go lo
  where go i | i > hi = pure () | otherwise = body i *> go (i+1)

{-# INLINE loopStep #-}
loopStep :: Applicative f => Int -> Int -> Int -> (Int -> f ()) -> f ()
loopStep start stride hi body = go start
  where go x | x > hi = pure () | otherwise = body x *> go (x+stride)

padInt :: Int -> Int -> String -> String
padInt width n tailStr = go width (max 0 n) tailStr
  where go w v acc | w <= 1 && v < 10 = toEnum (48 + v) : acc
                   | otherwise = let (q, r) = quotRem v 10 in go (w - 1) q (toEnum (48 + r) : acc)

{-# INLINE ship #-}
ship :: Applicative f => (Shape -> f ()) -> Game -> f ()
ship at g =
  at (Tri sea (P (-24) 1) (P (-39-flame) 5) (P (-24) 9))
  *> at (Tri foam (P (-27) 2) (P (-36-flame) 5) (P (-27) 8))
  *> at (Sprite Ace (-34) (-25+bobble) 74 44)
  *> when (reload g >= 7) (at (Tri cream (P 38 2) (P 48 4) (P 38 6)))
  *> loopRange 1 (speed g) (\n ->
       let pod = place (P (-22) (11-n*12)) at
       in pod (Box ink (-6) (-2) 12 6) *> pod (Box gold (-7) (-1) 9 4)
          *> pod (Tri foam (P (-7) (-1)) (P (-14-flame) 1) (P (-7) 3)))
  *> loopRange 1 (spread g) (\n -> at (Box gold 11 (9+2*n) (12+n*2) 3))
  *> when (seeker g) (at (Oval ink (-1) 12 24 8) *> at (Box coral 3 14 15 4) *> at (Tri gold (P 17 12) (P 25 15) (P 17 19)))
  where
    flame = if focused g then 2 else 3 + mod (tick g) 7
    bobble = mod (div (tick g) 9) 2

{-# INLINE cherrySprite #-}
cherrySprite :: Applicative f => (Shape -> f ()) -> f ()
cherrySprite at =
  at (Tri melon (P 0 (-4)) (P 3 (-15)) (P 6 (-16))) *> at (Tri melon (P 4 (-12)) (P 9 (-18)) (P 13 (-17)))
  *> at (Oval plum (-8) (-7) 17 16) *> at (Oval coral (-7) (-7) 14 13) *> at (Oval cream (-4) (-5) 4 3)

{-# INLINE monarch #-}
monarch :: Applicative f => (Shape -> f ()) -> Foe -> f ()
monarch at f =
  at (Tri sea (P 79 25) (P (111+wake) 34) (P 81 36)) *> at (Tri foam (P 81 27) (P (105+wake) 33) (P 81 33))
  *> at (Sprite Regent (-110) (-72) 220 126)
  *> when (mod (age f) 46 < 12)
       (at (Oval gem (-50) 23 7 4) *> at (Oval gem (-23) 23 7 4) *> at (Oval gem 2 23 7 4) *> at (Oval gem 27 23 7 4))
  where
    wake = mod (age f) 9
    gem = case bossPhase f of { Undertow -> gold; Whirlpool -> foam; Eclipse -> coral }

{-# INLINE enemy #-}
enemy :: Applicative f => (Shape -> f ()) -> Foe -> f ()
enemy out f = body *> when (prize f) (at (Tri gold (P (-5) (-27)) (P 5 (-27)) (P 0 (-22))))
  where
    at = place (pos f) out
    a = age f
    body = case kind f of
      Squid -> at (Sprite Lancer (-30) (-18) (58 + mod (div a 7) 3) 36)
      Puffer -> let swell = max 0 (7 - abs (mod a 78 - 40))
                in at (Sprite Minefish (-27-swell) (-20-swell) (55+2*swell) (39+2*swell))
      Crab -> let reach = if mod a 108 >= 45 && mod a 108 <= 76 then 9 else 0
                  claw y = let cl = place (P (-20-reach) y) at
                           in cl (Box sea 0 (-3) (18+reach) 7) *> cl (Oval plum (-8) (-6) 16 12)
                              *> cl (Tri coral (P (-4) (-5)) (P (-15) (-8)) (P (-10) (-1)))
                              *> cl (Tri gold (P (-4) 5) (P (-14) 7) (P (-9) 0))
              in claw (-12) *> claw 12
                 *> at (Tri plum (P 0 (-16)) (P 24 (-10)) (P 20 12)) *> at (Oval ink (-20) (-16) 42 34)
                 *> at (Oval coral (-19) (-16) 39 28) *> at (Oval gold (-16) (-12) 31 17)
                 *> at (Box ink (-17) (-7) 24 8) *> at (Box foam (-15) (-6) 8 4) *> at (Box foam (-3) (-6) 7 4)
      Pudding -> monarch at f
      Admiral n -> at (Sprite (flagArt n) (-102) (-60) 204 120)

{-# INLINE dessertEffects #-}
dessertEffects :: Applicative f => (Shape -> f ()) -> Foe -> f ()
dessertEffects out f =
  maybe (pure ()) renderCherry (cherry f) *> maybe (pure ()) renderRay (caramel f)
  *> traverse_ chain (broadsides f)
  where
    chain (Rangefinder gap) =
      loopStep 18 24 536 (\x -> out (Box foam x (gap-28) 6 1) *> out (Box foam x (gap+28) 6 1))
      *> out (Label foam 28 (gap-9) 13 "PASSAGE")
    chain (AnchorChain links) = traverse_ (\p ->
      let at = place p out
      in at (Oval plum (-6) (-6) 13 13) *> at (Tri gold (P 0 (-6)) (P 5 0) (P 0 6))
         *> at (Tri cream (P 0 (-6)) (P (-5) 0) (P 0 6))) links
    renderCherry c =
      let radius' = 11 + fuse c `div` 3
          atLand = place (landing c) out
          atFruit = place (fruit c) out
      in loopRange 0 7 (\angle ->
           let radians = fromIntegral angle*pi/4 :: Double
               u = round (fromIntegral radius'*cos radians)
               v = round (fromIntegral radius'*sin radians)
           in atLand (Oval gold (u-1) (v-1) 3 3))
         *> cherrySprite atFruit
         *> when (fuse c < 30 && even (fuse c `div` 4)) (atFruit (Oval cream (-5) (-5) 10 10))
    renderRay r
      | burning r = ribbon coral 8 *> ribbon gold 5 *> ribbon cream 2
      | otherwise = loopStep 0 13 u (\x -> out (Box gold x (rayHeight r x) 7 2))
                    *> out (Oval gold (u-9) (v-9) 18 18) *> out (Oval cream (u-5) (v-5) 10 10)
      where
        P u v = nozzle r
        h = rayHeight r 0
        ribbon c width = out (Tri c (P 0 (h-width)) (P u (v-width)) (P u (v+width)))
                      *> out (Tri c (P 0 (h-width)) (P u (v+width)) (P 0 (h+width)))

{-# INLINE landmark #-}
landmark :: Applicative f => (Shape -> f ()) -> Int -> Int -> f ()
landmark out sector t = when (sector >= 2 && sector <= 10) $
  loopRange 0 3 (\i -> silhouette (place (P (mod (i*224-t `div` 3) 896-80) 334) out))
  where
    c = tide (route sector)
    silhouette at = case sector of
      2 -> at (Box c 7 (-66) 5 66) *> at (Box c 43 (-66) 5 66) *> at (Box c 0 (-71) 55 6) *> at (Box c 3 (-59) 49 4)
      3 -> at (Tri c (P (-8) 0) (P 10 (-59)) (P 26 0)) *> at (Oval foam 6 (-60) 7 4)
      4 -> at (Box c 5 (-30) 6 30) *> at (Tri c (P 9 (-13)) (P (-13) (-31)) (P 7 (-22))) *> at (Tri c (P 9 (-23)) (P 27 (-48)) (P 11 (-35)))
      5 -> at (Tri c (P 0 0) (P 22 (-88)) (P 37 0)) *> at (Tri c (P 26 0) (P 52 (-51)) (P 48 0))
      6 -> at (Box c 0 (-31) 60 31) *> at (Box c 3 (-73) 9 50) *> at (Box c 43 (-61) 7 45) *> at (Tri c (P 16 (-31)) (P 34 (-46)) (P 35 (-31)))
      7 -> at (Tri c (P 0 (-9)) (P 42 (-81)) (P 42 (-9))) *> at (Box c 43 (-84) 3 84) *> at (Tri c (P 46 (-11)) (P 46 (-66)) (P 68 (-11)))
      8 -> at (Tri c (P (-21) 0) (P 7 (-48)) (P 24 0)) *> at (Tri c (P 10 0) (P 54 (-78)) (P 67 0))
      9 -> at (Tri c (P (-30) 0) (P 20 (-71)) (P 85 0)) *> at (Oval coral 15 (-73) 12 4)
      10 -> at (Tri c (P (-26) 0) (P (-8) (-81)) (P 5 0)) *> at (Tri c (P 0 0) (P 25 (-113)) (P 43 0)) *> at (Oval plum 16 (-80) 13 8)
      _ -> pure ()

{-# INLINE background #-}
background :: Applicative f => (Shape -> f ()) -> Int -> Int -> f ()
background out sector t =
  out (Box (sky zone) 0 0 720 405) *> out (Oval 0x49596e 453 60 128 128) *> out (Oval 0x937568 462 69 110 110)
  *> out (Oval (sky zone) 474 63 103 103)
  *> loopRange 1 44 (\i -> let s = 2+mod i 4 in out (Oval sea (mod (i*137-div t 3) 770-24) (58+mod (i*47) 248) s s))
  *> loopRange 0 6 (\i ->
       let h = 23+mod (i*37) 49; at = place (P (mod (i*125-div t 2) 875-90) 319) out
       in at (Tri (tide zone) (P (-65) 19) (P 12 (-h)) (P 76 19)) *> at (Tri 0x35798a (P (-7) (12-h)) (P 12 (-h)) (P 29 (14-h))))
  *> landmark out sector t
  *> out (Box (tide zone) 0 336 720 34) *> out (Box foam 0 338 720 2)
  *> loopRange 0 19 (\i -> out (Box 0x468d94 (mod (i*79-t) 790-42) (345+mod i 3*6) 39 2))
  where zone = route sector

{-# INLINE renderScene #-}
renderScene :: Applicative f => (Shape -> f ()) -> Game -> f ()
renderScene out g = background out (stage g) (tick g) *> world *> hud *> overlay
  where
    zone = route (stage g)
    stageLabel = stageTitle zone
    spoon f = case scoop f of
      Just (Mark y) -> loopStep (mod (tick g) 20) 20 719 (\x -> out (Box gold x (y-1) 10 2))
        *> out (Label gold 19 (y-23) 16 "SPOON INCOMING!")
      Just (Sweep (P x y)) -> out (Box foam (x+20) (y-5) (720-x) 10) *> out (Oval cream x (y-14) 41 28)
                              *> out (Oval foam (x+4) (y-10) 31 18)
      Nothing -> pure ()
    atPilot = place (pilot g) out
    world = traverse_ spoon (foes g) *> traverse_ (dessertEffects out) (foes g) *> traverse_ (enemy out) (foes g)
      *> traverse_ (\(Crate item q) ->
           let at = place q out
           in at (Oval ink (-13) (-13) 27 27) *> at (Oval gold (-11) (-11) 23 23) *> at (Oval deep (-8) (-8) 17 17)
              *> at (Label cream (-5) (-8) 14 (case item of { Repair -> "+"; PearlCharm -> "P"; Reactor -> "R" }))) (cargo g)
      *> when (lance g > 0) (let P x y = pilot g in out (Box sea x (y-9) (720-x) 18)
              *> out (Box foam x (y-5) (720-x) 10) *> out (Box cream x (y-1) (720-x) 3))
      *> when (surge g > 0) (let r = fromIntegral (36-surge g)*16 :: Double; P px0 py0 = pilot g in
           loopRange 0 63 (\i -> let a = fromIntegral i*pi/32 :: Double
                                     x = px0 + round (r*cos a); y = py0 + round (r*sin a)
                                 in out (Oval foam (x-4) (y-4) 8 8)))
      *> traverse_ (\p -> let at = place p out in at (Oval plum (-10) (-8) 20 16)
                          *> at (Oval gold (-9) (-8) 18 13) *> at (Box cream (-2) (-6) 4 9)) (capsules g)
      *> traverse_ (\(Shot (P x y) _) -> out (Box foam (x-6) (y-2) 13 4)) (shots g)
      *> traverse_ (\(Shot p _) -> let at = place p out in at (Tri gold (P (-4) (-2)) (P (-12) 0) (P (-4) 2))
                                   *> at (Oval cream (-5) (-3) 13 6) *> at (Box coral 1 (-2) 5 4)) (missiles g)
      *> traverse_ (\q -> let at = place q out in at (Tri sea (P (-6) (-2)) (P (-12) (-7)) (P 1 0))
                          *> at (Oval ink (-10) (-6) 22 14) *> at (Oval gold (-9) (-6) 20 11)
                          *> at (Oval foam (-4) (-5) 10 7) *> at (Box cream 6 (-1) 8 3)) (escorts g)
      *> traverse_ (\(Spark q n) -> let r = 18-n; at = place q out in
           at (Oval gold (r-2) (-2) 5 5) *> at (Oval gold (-r-2) (-2) 5 5) *> at (Oval gold (-2) (r-2) 5 5)
           *> at (Oval gold (-2) (-r-2) 5 5) *> at (Oval gold (r-2) (r-2) 5 5) *> at (Oval gold (-r-2) (-r-2) 5 5)) (sparks g)
      *> when (shield g) (atPilot (Oval foam (-25) (-24) 51 46) *> atPilot (Oval deep (-22) (-21) 45 40))
      *> when (mod (div (grace g) 5) 2 == 0) (ship atPilot g)
      *> forPellets_ (hazards g) (\b ->
           let P bx by = pelletAt b
               rim = case pelletStyle b of { Needle -> 0xff567e; Pearl -> 0x71c7ff; Ember -> gold }
           in out (Oval ink (bx-5) (by-5) 11 11) *> out (Oval rim (bx-4) (by-4) 9 9) *> out (Oval cream (bx-2) (by-2) 5 5))
      *> when (focused g) (atPilot (Oval ink (-5) (-5) 11 11)
           *> atPilot (Oval cream (-coreRadius) (-coreRadius) (2*coreRadius+1) (2*coreRadius+1)))
    slot n name = let x = 90+(n-1)*108; active = gauge g == n
                  in out (Box (if active then gold else deep) x 374 104 25)
                     *> out (Label (if active then ink else cream) (x+7) 378 15 name)
    speedTxt  = case speed g of  { 0 -> "SPEED  0";  1 -> "SPEED  1";  _ -> "SPEED  2" }
    spreadTxt = case spread g of { 0 -> "SPREAD  0"; 1 -> "SPREAD  1"; _ -> "SPREAD  2" }
    optTxt    = case options g of { 0 -> "OPTION  0"; 1 -> "OPTION  1"; _ -> "OPTION  2" }
    findBoss [] = Nothing
    findBoss (f:fs) | isBoss f = Just f | otherwise = findBoss fs
    hud = out (Box ink 0 0 720 40) *> out (Box melon 0 38 (min 720 (div (tick g*720) bossTime)) 2)
          *> out (Label cream 16 8 20 ("SCORE  " ++ padInt 6 (score g) ""))
          *> out (Label gold 541 8 17 ("LIFE " ++ padInt 1 (lives g) ("   復活珠 " ++ padInt 1 (charms g) "")))
          *> out (Box ink 0 368 720 37) *> out (Label foam 14 378 14 "CAPSULE")
          *> slot 1 speedTxt *> slot 2 spreadTxt *> slot 3 (if shield g then "SHIELD  ON" else "SHIELD")
          *> slot 4 optTxt *> slot 5 (if seeker g then "SEEKER  ON" else "SEEKER")
          *> out (Label foam 635 378 15 "X  EQUIP")
          *> out (Label foam 172 11 14 ("C " ++ padInt 3 (energy g) "%")) *> out (Label cream 242 10 16 stageLabel)
          *> case findBoss (foes g) of
               Just f -> out (Label cream 409 4 12 (patternName (bossPhase f)))
                      *> out (Box sea 407 22 105 5) *> out (Box coral 407 22 (div (hp f*105) (hull f)) 5)
               Nothing -> pure ()
    patternName Undertow = "I   /   UNDERTOW"
    patternName Whirlpool = "II   /   WHIRLPOOL"
    patternName Eclipse = "III   /   ECLIPSE"
    card heading detail foot =
      out (Box sea 129 101 469 207) *> out (Box ink 122 94 469 207) *> out (Box melon 122 94 469 4)
      *> out (Label gold 150 110 22 "潮蝕    /    KUROSHIO")
      *> out (Label cream 148 140 46 heading) *> out (Label foam 150 206 18 detail)
      *> out (Label gold 150 254 20 foot)
    overlay = case phase g of
      Title -> out (Box ink 60 86 600 222) *> out (Box gold 60 86 600 3) *> out (Sprite Ace 449 121 184 108)
               *> out (Label gold 85 107 19 "潮蝕    /    KUROSHIO") *> out (Label cream 83 145 46 "TIDAL ECLIPSE")
               *> out (Label gold 85 222 20 "ENTER / SPACE     Launch & fire")
               *> out (Label cream 85 254 15 "C  潮撃波     SHIFT + C  波動砲")
               *> out (Label foam 85 278 14 "ARROWS  Move     SHIFT  Focus     X  Equip     P  Pause")
      Port -> out (Box ink 70 86 580 216) *> out (Box gold 70 86 580 3) *> out (Label gold 94 102 20 (clearTitle zone))
              *> out (Label cream 94 134 26 "補給港   /   装備を選んで次の海域へ")
              *> out (Label foam 94 183 17 "1   船体修理   +3 LIFE     /     Space でも選択")
              *> out (Label foam 94 210 17 ("2   復活珠       " ++ padInt 1 (charms g) " / 3  個     +1 LIFE"))
              *> out (Label foam 94 237 17 ("3   炉心強化   Lv." ++ padInt 1 (reactor g) " / 5     +1 LIFE"))
              *> out (Label gold 94 274 15 ("NEXT   /   " ++ waters (route (stage g+1))))
      Paused -> card "ON A BREAK" "Your order is on hold." "P   /   Resume"
      Lost -> card "ORDER UP!" ("Final score    " ++ padInt 1 (score g) "") "ENTER   /   Try again"
      Clear -> card "ALL SEAS CLEAR" ("全十海域制覇    SCORE  " ++ padInt 1 (score g) "") "ENTER   /   Fly again"
      Playing | caution (tick g) ->
        let off = -20 + mod (tick g) 25
        in out (Box 0x341e31 0 128 720 132) *> out (Box coral 0 129 720 2) *> out (Box coral 0 257 720 2)
           *> loopStep off 25 720 (\x -> out (Tri gold (P x 133) (P (x+13) 133) (P (x+4) 139)))
           *> loopStep off 25 720 (\x -> out (Tri gold (P x 246) (P (x+13) 246) (P (x+4) 252)))
           *> out (Label gold 64 149 48 "CAUTION") *> out (Label cream 66 209 20 (cautionTitle zone))
           *> out (Sprite (flagArt (stage g)) 450 140 180 105)
      Playing | grace g > 110 -> out (Label gold 26 45 17 "復活珠発動   /   REVIVE")
              | tick g < 80 -> out (Label cream 24 47 19 stageLabel)
              | otherwise -> pure ()

newtype DList a = DList { runDList :: [Shape] -> [Shape] }
instance Functor DList where fmap _ (DList f) = DList f
instance Applicative DList where
  {-# INLINE pure #-}; pure _ = DList id
  {-# INLINE (*>) #-}; DList f *> DList g = DList (f . g)
  DList f <*> DList g = DList (f . g)

scene :: Game -> [Shape]
scene g = runDList (renderScene (\s -> DList (s :)) g) []
