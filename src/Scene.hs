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

ink, deep, sea, foam, melon, gold, coral, cream, plum, skyBlue :: Color
ink = 0x142436
deep = 0x193853
sea = 0x276678
foam = 0x91ddcf
melon = 0x50c59e
gold = 0xffcb64
coral = 0xf47968
cream = 0xfff3ce
plum = 0x993e60
skyBlue = 0x71c7ff

craftName :: Craft -> String
craftName Kuroshio = "黒潮丸"
craftName Hayate   = "疾風・鉄火"
craftName Genbu    = "玄武・大皿"

rankName :: Rank -> String
rankName Mild   = "MILD"
rankName Arcade = "ARCADE"
rankName Mania  = "ECLIPSE"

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

showLv :: Int -> Int -> String -> String
showLv lv maxLv rest
  | lv >= maxLv = "MAX" ++ rest
  | otherwise   = "Lv." ++ padInt 1 lv rest

{-# INLINE ship #-}
ship :: Applicative f => (Shape -> f ()) -> Game -> f ()
ship at g =
  when (od > 0)
    (at (Oval gold (-36) (-22) 68 44) *> at (Oval deep (-32) (-19) 60 38)
     *> at (Tri gold (P (-26) (-2)) (P (-52-flame) 5) (P (-26) 12)))
  *> hullExtraBefore
  *> at (Tri plumeOuter (P (-24) 1) (P (-40-flame) 5) (P (-24) 9))
  *> at (Tri plumeInner (P (-27) 2) (P (-36-flame) 5) (P (-27) 8))
  *> at (Sprite Ace (-34) (-25+bobble) 74 44)
  *> hullExtraAfter
  *> when (reload g >= 2 && firingFlash) (at (Tri cream (P 38 1) (P 52 4) (P 38 7)))
  *> loopRange 1 (min 3 (speed g)) (\n ->
       let pod = place (P (-22) (13-n*10)) at
       in pod (Box ink (-6) (-2) 12 6) *> pod (Box accent (-7) (-1) 9 4)
          *> pod (Tri plumeInner (P (-7) (-1)) (P (-14-flame) 1) (P (-7) 3)))
  *> loopRange 1 (min 3 (spread g)) (\n -> at (Box accent 11 (8+2*n) (12+n*2) 3))
  *> when (seeker g > 0) (at (Oval ink (-1) 12 24 8) *> at (Box coral 3 14 15 4) *> at (Tri gold (P 17 12) (P 25 15) (P 17 19)))
  where
    cr = craft g
    od = overdrive g
    firingFlash = mod (tick g) 4 < 2
    flame = if focused g then 3 else 4 + mod (tick g) 8 + (if od > 0 then 5 else 0) + (if cr == Hayate then 4 else 0)
    bobble = mod (div (tick g) 9) 2
    (plumeOuter, plumeInner, accent) = case cr of
      Kuroshio -> (if od > 0 then gold else sea,   if od > 0 then cream else foam,  gold)
      Hayate   -> (coral,                          gold,                            coral)
      Genbu    -> (melon,                          foam,                            melon)
    hullExtraBefore = case cr of
      Kuroshio -> pure ()
      Hayate ->
        -- Swept-forward crimson canard wings + twin afterburners
        at (Tri plum (P (-18) (-10)) (P 16 (-26)) (P 6 (-8)))
        *> at (Tri coral (P (-14) (-10)) (P 12 (-22)) (P 4 (-9)))
        *> at (Tri plum (P (-18) 14) (P 16 28) (P 6 12))
        *> at (Tri coral (P (-14) 14) (P 12 24) (P 4 13))
      Genbu ->
        -- Heavy emerald twin armored pontoons
        at (Oval ink (-28) (-28) 54 14) *> at (Oval melon (-26) (-26) 50 10)
        *> at (Oval ink (-28) 16 54 14) *> at (Oval melon (-26) 18 50 10)
    hullExtraAfter = case cr of
      Kuroshio -> pure ()
      Hayate ->
        -- Twin long piercing lance barrels
        at (Box coral 22 (-5) 24 3) *> at (Box cream 26 (-4) 18 1)
        *> at (Box coral 22 7 24 3) *> at (Box cream 26 8 18 1)
      Genbu ->
        -- Heavy siege cannon collar
        at (Box gold 20 (-4) 20 12) *> at (Box melon 22 (-2) 18 8) *> at (Box cream 28 0 10 4)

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
enemy out f =
  when (isBoss f && bossPhase f == Eclipse && mod a 16 < 8)
    (at (Oval coral (-68) (-54) 136 108) *> at (Oval deep (-62) (-48) 124 96))
  *> body
  *> when (flash f > 0)
       (let r = min 44 (radius (kind f) - 2)
        in at (Oval cream (-r) (-r `div` 2 - 4) (r*2) (r + 8)))
  *> when (prize f) (at (Tri gold (P (-5) (-27)) (P 5 (-27)) (P 0 (-22))))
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
      Vanguard _ ->
        let pulseR = 2 + mod (a `div` 5) 4
        in at (Tri coral (P (-16) (-28)) (P 28 (-12)) (P 12 (-4)))
           *> at (Tri coral (P (-16) 28) (P 28 12) (P 12 4))
           *> at (Sprite Minefish (-44) (-30) 88 60)
           *> at (Oval gold (-14-pulseR) (-10-pulseR) (20+pulseR*2) (20+pulseR*2))
           *> at (Oval cream (-9) (-5) 10 10)
      Pudding -> monarch at f
      Admiral n -> at (Sprite (flagArt n) (-102) (-60) 204 120)

{-# INLINE dessertEffects #-}
dessertEffects :: Applicative f => (Shape -> f ()) -> Foe -> f ()
dessertEffects out f =
  maybe (pure ()) renderCherry (cherry f) *> maybe (pure ()) renderRay (caramel f)
  *> traverse_ chain (broadsides f)
  where
    halfGap = broadsideHalfGap f
    chain (Rangefinder gap) =
      loopStep 18 24 536 (\x -> out (Box foam x (gap-halfGap+1) 6 1) *> out (Box foam x (gap+halfGap-1) 6 1))
      *> out (Label foam 24 (gap-8) 14 "▲ 安全通路  PASSAGE ▼")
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
      | burning r = ribbon coral 9 *> ribbon gold 5 *> ribbon cream 2
      | otherwise = loopStep 0 13 u (\x -> out (Box gold x (rayHeight r x) 7 2))
                    *> out (Oval gold (u-9) (v-9) 18 18) *> out (Oval cream (u-5) (v-5) 10 10)
                    *> out (Label gold (max 24 (u - 240)) (clamp 48 338 (v - 24)) 13 "熱線チャージ中！ 点線から離れろ")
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
  out (Box (sky zone) (-16) (-16) 752 437) *> out (Oval 0x49596e 453 60 128 128) *> out (Oval 0x937568 462 69 110 110)
  *> out (Oval (sky zone) 474 63 103 103)
  *> loopRange 1 44 (\i -> let s = 2+mod i 4 in out (Oval sea (mod (i*137-div t 3) 770-24) (58+mod (i*47) 248) s s))
  *> loopRange 0 6 (\i ->
       let h = 23+mod (i*37) 49; at = place (P (mod (i*125-div t 2) 875-90) 319) out
       in at (Tri (tide zone) (P (-65) 19) (P 12 (-h)) (P 76 19)) *> at (Tri 0x35798a (P (-7) (12-h)) (P 12 (-h)) (P 29 (14-h))))
  *> landmark out sector t
  *> out (Box (tide zone) (-16) 336 752 38) *> out (Box foam (-16) 338 752 2)
  *> loopRange 0 19 (\i -> out (Box 0x468d94 (mod (i*79-t) 790-42) (345+mod i 3*6) 39 2))
  where zone = route sector

{-# INLINE renderScene #-}
renderScene :: Applicative f => (Shape -> f ()) -> Game -> f ()
renderScene out g = background wOut (stage g) (tick g) *> world *> hud *> overlay
  where
    zone = route (stage g)
    stageLabel = stageTitle zone
    cr = craft g
    shk = shake g
    cam = if shk <= 0 || phase g /= Playing then P 0 0
          else let amp = (shk + 2) `div` 3
               in P ((mod (tick g * 7) 5 - 2) * amp) ((mod (tick g * 11) 5 - 2) * amp)
    wOut = if shk <= 0 || phase g /= Playing then out else place cam out
    spoon f = case scoop f of
      Just (Mark y) ->
        let warn = if kind f == Pudding
                     then "注意！ 巨大スプーン突撃 — 上下へ避けろ"
                     else "注意！ 高速突撃ライン — 上下へ避けろ"
        in loopStep (mod (tick g) 20) 20 719 (\x -> wOut (Box gold x (y-1) 10 2))
           *> wOut (Label gold 268 (y-22) 14 warn)
      Just (Sweep (P x y)) ->
        let barCol = if kind f == Pudding then foam else coral
        in wOut (Box barCol (x+20) (y-6) (720-x) 12) *> wOut (Oval cream x (y-14) 42 28)
           *> wOut (Oval (if kind f == Pudding then foam else gold) (x+4) (y-10) 32 20)
      Nothing -> pure ()
    atPilot = place (pilot g) wOut
    shotColor = if overdrive g > 0 then gold else if focused g then skyBlue else foam
    beamOuter = if cr == Hayate then coral else sea
    beamMid   = if cr == Hayate then gold else skyBlue
    world = traverse_ spoon (foes g) *> traverse_ (dessertEffects wOut) (foes g) *> traverse_ (enemy wOut) (foes g)
      *> traverse_ (\(Crate item q) ->
           let at = place q wOut
               (sym, sub) = case item of
                 Repair     -> ("+", "修理+1")
                 PearlCharm -> ("P", "復活珠")
                 Reactor    -> ("R", "炉心UP")
           in at (Oval ink (-13) (-13) 27 27) *> at (Oval gold (-11) (-11) 23 23) *> at (Oval deep (-8) (-8) 17 17)
              *> at (Label cream (-5) (-9) 14 sym) *> at (Label gold (-18) 15 11 sub)) (cargo g)
      *> when (lance g > 0) (let P x y = pilot g in wOut (Box beamOuter x (y-14) (720-x) 28)
              *> wOut (Box beamMid x (y-9) (720-x) 18) *> wOut (Box cream x (y-3) (720-x) 6))
      *> when (surge g > 0) (let r = fromIntegral (36-surge g)*16 :: Double; P px0 py0 = pilot g in
           loopRange 0 63 (\i -> let a = fromIntegral i*pi/32 :: Double
                                     x = px0 + round (r*cos a); y = py0 + round (r*sin a)
                                 in wOut (Oval gold (x-5) (y-5) 10 10) *> wOut (Oval cream (x-3) (y-3) 6 6)))
      *> traverse_ (\s -> let at = place s wOut in
           at (Oval gold (-6) (-6) 12 12) *> at (Tri cream (P 0 (-8)) (P 4 0) (P 0 8))
           *> at (Tri cream (P (-8) 0) (P 0 (-3)) (P 8 0))) (stars g)
      *> traverse_ (\p -> let at = place p wOut in at (Oval plum (-10) (-8) 20 16)
                          *> at (Oval gold (-9) (-8) 18 13) *> at (Box cream (-2) (-6) 4 9)) (capsules g)
      *> traverse_ (\(Shot (P x y) _ pow) ->
           if pow < 0
             then wOut (Box coral (x-12) (y-2) 26 5) *> wOut (Box cream (x-8) (y-1) 20 2)
             else if pow >= 2
               then wOut (Oval melon (x-8) (y-5) 18 10) *> wOut (Oval gold (x-5) (y-3) 12 6) *> wOut (Oval cream (x-2) (y-2) 6 4)
               else if focused g
                 then wOut (Box shotColor (x-9) (y-3) 20 6) *> wOut (Box cream (x-6) (y-1) 15 2)
                 else wOut (Box shotColor (x-7) (y-2) 15 5) *> wOut (Box cream (x-4) (y-1) 10 2)) (shots g)
      *> traverse_ (\(Shot p _ _) -> let at = place p wOut in at (Tri gold (P (-4) (-2)) (P (-14) 0) (P (-4) 2))
                                     *> at (Oval cream (-5) (-3) 14 6) *> at (Box coral 1 (-2) 6 4)) (missiles g)
      *> traverse_ (\q ->
           let at = place q wOut
               oc = if overdrive g > 0 then gold else case cr of { Hayate -> coral; Genbu -> melon; Kuroshio -> gold }
           in if cr == Genbu
                then at (Oval melon (-12) (-12) 24 24) *> at (Oval deep (-8) (-8) 16 16)
                     *> at (Oval gold (-5) (-5) 10 10) *> at (Oval cream (-2) (-2) 4 4)
                else at (Tri sea (P (-6) (-2)) (P (-12) (-7)) (P 1 0))
                     *> at (Oval ink (-10) (-6) 22 14) *> at (Oval oc (-9) (-6) 20 11)
                     *> at (Oval foam (-4) (-5) 10 7) *> at (Box cream 6 (-1) 8 3)) (escorts g)
      *> traverse_ (\(Spark q n kindTag) -> let at = place q wOut in case kindTag of
           1 -> at (Box gold (-7) (-1) 15 3) *> at (Box cream (-1) (-7) 3 15)
           2 -> let d = 10 - n in at (Oval skyBlue (d-2) (-d) 5 5) *> at (Oval cream (-d) (d-2) 4 4)
           _ -> let r = 19 - n in
                at (Oval gold (r-2) (-2) 6 6) *> at (Oval gold (-r-2) (-2) 6 6) *> at (Oval coral (-2) (r-2) 5 5)
                *> at (Oval coral (-2) (-r-2) 5 5) *> at (Oval cream (r-2) (r-2) 4 4) *> at (Oval cream (-r-2) (-r-2) 4 4)) (sparks g)
      *> when (shield g >= 4) (atPilot (Oval skyBlue (-34) (-33) 69 64) *> atPilot (Oval deep (-31) (-30) 63 58))
      *> when (shield g >= 3) (atPilot (Oval gold (-31) (-30) 63 58) *> atPilot (Oval deep (-28) (-27) 57 52))
      *> when (shield g >= 2) (atPilot (Oval melon (-28) (-27) 57 52) *> atPilot (Oval deep (-25) (-24) 51 46))
      *> when (shield g >= 1) (atPilot (Oval foam (-25) (-24) 51 46) *> atPilot (Oval deep (-22) (-21) 45 40))
      *> when (mod (div (grace g) 5) 2 == 0) (ship atPilot g)
      *> forPellets_ (hazards g) (\b ->
           let P bx by = pelletAt b
               rim = case pelletStyle b of { Needle -> 0xff567e; Pearl -> skyBlue; Ember -> gold }
           in wOut (Oval ink (bx-5) (by-5) 11 11) *> wOut (Oval rim (bx-4) (by-4) 9 9) *> wOut (Oval cream (bx-2) (by-2) 5 5))
      *> when (focused g) (atPilot (Oval ink (-5) (-5) 11 11)
           *> atPilot (Oval cream (-coreRadius) (-coreRadius) (2*coreRadius+1) (2*coreRadius+1)))
    slotBg n =
      let x = 90+(n-1)*108; active = gauge g == n; maxed = slotMaxed g n
          bg = if active then (if maxed then coral else gold) else deep
      in out (Box bg x 374 104 25)
    slotText n name =
      let x = 90+(n-1)*108; active = gauge g == n; maxed = slotMaxed g n
      in out (Label (if active then ink else if maxed then gold else cream) (x+7) 379 13 name)
    maxShd = maxShieldFor cr
    speedTxt  = case speed g of   { 0 -> "SPEED  0";  1 -> "SPEED  1";  2 -> "SPEED  2";  3 -> "SPEED  3";  _ -> "SPEED MAX" }
    spreadTxt = case spread g of  { 0 -> "WEAPON 0";  1 -> "WEAPON 1";  2 -> "WEAPON 2";  3 -> "WEAPON 3";  _ -> "WEAPON MAX" }
    shieldTxt = if shield g >= maxShd then "SHIELD MAX" else "SHIELD " ++ padInt 1 (shield g) ""
    optTxt    = case options g of { 0 -> "OPTION 0";  1 -> "OPTION 1";  2 -> "OPTION 2";  3 -> "OPTION 3";  _ -> "OPTION MAX" }
    seekTxt   = case seeker g of  { 0 -> "SEEKER 0";  1 -> "SEEKER 1";  2 -> "SEEKER 2";  _ -> "SEEKER MAX" }
    equipHint
      | gauge g == 0 = "P  ガイド"
      | slotMaxed g (gauge g) = "[X] 覚醒!"
      | otherwise = "[X] 装備!"
    findHeavy [] = Nothing
    findHeavy (f:fs) | isBoss f || isElite f = Just f | otherwise = findHeavy fs
    heavyTarget = findHeavy (foes g)
    mult = multiplier g
    cReadyTxt = if energy g >= 100 then "[C] 必殺OK!" else "C " ++ padInt 3 (energy g) "%"
    noUpgrades = speed g == 0 && spread g == 0 && options g == 0 && seeker g == 0
                 && shield g == (if cr == Genbu then 1 else 0)
    coachEquip = phase g == Playing && gauge g > 0 && noUpgrades
    hudBoxes =
      out (Box ink 0 0 720 40) *> out (Box melon 0 38 (min 720 (div (tick g*720) bossTime)) 2)
      *> out (Box ink 0 368 720 37)
      *> slotBg 1 *> slotBg 2 *> slotBg 3 *> slotBg 4 *> slotBg 5
      *> (case heavyTarget of
            Just f -> out (Box sea 407 23 114 6) *> out (Box coral 407 23 (max 0 (div (hp f*114) (hull f))) 6)
            Nothing -> when (overdrive g > 0)
              (out (Box deep 412 23 102 5) *> out (Box gold 412 23 (min 102 (div (overdrive g * 102) 360)) 5)))
      *> when coachEquip (out (Box ink 104 343 512 22) *> out (Box gold 104 343 512 2))
    hudLabels =
      out (Label cream 14 9 19 ("SCORE  " ++ padInt 7 (score g) ""))
      *> out (Label (if energy g >= 100 then gold else foam) 168 12 13 cReadyTxt)
      *> out (Label cream 246 11 15 stageLabel)
      *> out (Label gold 545 10 15 ("LIFE " ++ padInt 1 (lives g) ("   復活珠 " ++ padInt 1 (charms g) "")))
      *> out (Label foam 14 379 13 "CAPSULE")
      *> slotText 1 speedTxt *> slotText 2 spreadTxt *> slotText 3 shieldTxt *> slotText 4 optTxt *> slotText 5 seekTxt
      *> out (Label (if gauge g > 0 then gold else foam) 633 379 13 equipHint)
      *> (case heavyTarget of
            Just f ->
              let tag = if isBoss f then patternName (bossPhase f) else "ELITE   /   先遣巡洋艦"
              in out (Label cream 409 5 12 tag)
            Nothing ->
              if overdrive g > 0
                then out (Label gold 412 5 13 "OVERDRIVE!  覚醒連射中")
                else when (mult >= 2)
                       (out (Label (if mult >= 6 then coral else gold) 416 10 15 ("x" ++ padInt 1 mult ("  CHAIN " ++ padInt 2 (chain g) "")))))
      *> when coachEquip
           (out (Label gold 118 347 13 "▼ カプセル取得！ 強化したい枠が光っている時に [X] キーを押して装備しよう"))
    hud = hudBoxes *> hudLabels
    patternName Undertow = "I   /   UNDERTOW"
    patternName Whirlpool = "II   /   WHIRLPOOL"
    patternName Eclipse = "III   /   ECLIPSE"
    card heading detail foot =
      out (Box sea 114 96 492 214) *> out (Box ink 108 90 492 214) *> out (Box melon 108 90 492 4)
      *> out (Label gold 136 108 19 ("潮蝕   /   " ++ craftName cr ++ "  [" ++ rankName (rank g) ++ "]"))
      *> out (Label cream 134 138 40 heading) *> out (Label foam 136 198 17 detail)
      *> out (Label gold 136 244 16 foot)
      *> out (Label melon 136 272 13 "X キー : タイトル画面へ戻って機体・難易度を変更")
    overlay = case phase g of
      Title ->
        let selC = craft g
            selR = rank g
            shipBox idx c x name role line1 line2 theme =
              let active = selC == c
                  border = if active then theme else sea
                  bgCol  = if active then 0x1e3c58 else deep
              in out (Box border x 146 198 104)
                 *> out (Box bgCol (x+2) 148 194 100)
                 *> when active (out (Box theme x 146 198 4))
                 *> out (Label (if active then theme else cream) (x+10) 155 15 (idx ++ "  " ++ name))
                 *> out (Label (if active then cream else foam) (x+10) 177 11 role)
                 *> out (Label (if active then gold else foam) (x+10) 199 12 line1)
                 *> out (Label (if active then cream else foam) (x+10) 219 11 line2)
            rankPill r x labelTxt theme =
              let active = selR == r
              in out (Box (if active then theme else deep) x 76 86 24)
                 *> out (Label (if active then ink else foam) (x+9) 81 12 labelTxt)
            rankDesc = case selR of
              Mild   -> "入門 : 残機5・復活珠2・敵弾ゆっくりで安心"
              Arcade -> "標準 : 序盤やさしく段階的に熱くなる快適設定"
              Mania  -> "熟練 : 開幕から激しい弾幕 ＆ スコア1.5倍"
        in out (Box sea 38 52 650 304) *> out (Box ink 32 46 650 304) *> out (Box gold 32 46 650 3)
           *> out (Box sea 52 126 610 2) *> out (Box sea 52 258 610 2)
           -- Title & Difficulty selector (Up/Down)
           *> out (Label gold 52 58 15 "潮蝕   /   KUROSHIO   0.4")
           *> out (Label cream 50 78 36 "TIDAL ECLIPSE")
           *> out (Label foam 384 56 12 "▲▼ 上下キーで難易度選択")
           *> rankPill Mild 384 "MILD 入門" melon
           *> rankPill Arcade 476 "ARCADE 標準" gold
           *> rankPill Mania 568 "ECLIPSE 熟練" coral
           *> out (Label (case selR of { Mild -> melon; Arcade -> gold; Mania -> coral }) 384 105 12 rankDesc)
           -- 3 Ship selector cards (Left/Right)
           *> out (Label gold 52 130 12 "◀▶ 左右キーで出撃する自機を選択（3機種でショット・子機・必殺技が変化）")
           *> shipBox "1" Kuroshio 52  "黒潮丸"     "BALANCE / 広域制圧型"  "最大9方向拡散＋追従子機" "迷ったらコレ！王道万能機" foam
           *> shipBox "2" Hayate   258 "疾風・鉄火" "SPEED / 貫通＆自動照準" "雑魚貫通ランス＋自動狙撃" "高速移動＆長時間波動砲" coral
           *> shipBox "3" Genbu    464 "玄武・大皿" "HEAVY / 防弾ビット＆重砲" "敵弾消去ビット＋2倍重砲" "初期バリア付の鉄壁重装機" melon
           -- Launch & quick controls
           *> out (Label gold 52 266 17 "ENTER / SPACE     出撃！（押しっぱなしでオート連射）")
           *> out (Label cream 52 294 12 "矢印: 移動   SHIFT長押し: 低速＋集中砲火＋吸引   X: 光った枠を強化(MAX枠は覚醒)   C / SHIFT+C: 必殺技")
           *> out (Label melon 52 316 12 "ヒント: 敵弾にかすめる(グレイズ)とC＆倍率UP  /  プレイ中 P キーでいつでも詳しいガイド表示")
      Port ->
        let nxt = route (stage g + 1)
        in out (Box sea 56 68 616 264) *> out (Box ink 50 62 616 264) *> out (Box gold 50 62 616 3)
           *> out (Box sea 74 162 568 2)
           *> out (Label gold 74 78 18 (clearTitle zone ++ "   [" ++ craftName cr ++ "]"))
           *> out (Label cream 74 104 22 "補給港   —   報酬をひとつ選んで次の海域へ")
           *> out (Label melon 74 138 13 ("現在の状態 :   LIFE " ++ padInt 1 (lives g) ("/6     復活珠 " ++ padInt 1 (charms g) ("/3     炉心 Lv." ++ padInt 1 (reactor g) "/5"))))
           *> out (Label foam 74 174 15 "1   船体修理     LIFE +3 回復（最大6） — 迷ったらコレ！ [Space / Enter でも選択]")
           *> out (Label foam 74 203 15 ("2   復活珠補給   復活珠 +1（" ++ padInt 1 (charms g) "/3）＋ LIFE +1  — 残機0で自動蘇生＆弾消し"))
           *> out (Label foam 74 232 15 ("3   炉心強化     炉心 Lv." ++ padInt 1 (reactor g) "/5 → +1 ＋ LIFE +1  — 潮撃波・波動砲の威力UP"))
           *> out (Label gold 74 274 14 ("次の海域 :  " ++ stageTitle nxt ++ "   （敵旗艦 : " ++ flagship nxt ++ "）"))
      Paused ->
        let statusLine = craftName cr ++ " [" ++ rankName (rank g) ++ "] :  SPEED " ++ showLv (speed g) 4
              (" / WEAPON " ++ showLv (spread g) 4
              (" / SHIELD " ++ showLv (shield g) maxShd
              (" / OPTION " ++ showLv (options g) 4
              (" / SEEKER " ++ showLv (seeker g) 3 ""))))
        in out (Box sea 50 60 628 282) *> out (Box ink 44 54 628 282) *> out (Box melon 44 54 628 3)
           *> out (Box sea 68 132 580 2)
           *> out (Label gold 68 70 19 "PAUSED   /   一時停止・遊び方ガイド")
           *> out (Label melon 68 104 13 statusLine)
           *> out (Label cream 68 144 13 "・戦術のコツ : 道中は通常ショットで広く薙ぎ払い、硬い敵やボスは [SHIFT] 集中砲火で撃破！")
           *> out (Label foam 68 169 13 "・パワーアップ : 金印の敵を倒すと出るカプセルで下の枠が進む。欲しい枠で [X] を押して装備")
           *> out (Label foam 68 194 13 "・OVERDRIVE : すでに MAX の枠で [X] を押すと、6秒間の超連射 ＋ Cゲージ40%回復！")
           *> out (Label foam 68 219 13 "・必殺技 (C 100%) : [C] 潮撃波＝全弾スター変換＆無敵  /  [SHIFT+C] 波動砲＝高威力貫通ビーム")
           *> out (Label cream 68 245 13 "・補給品 :  [+] 船体修理 (LIFE+1)    [P] 復活珠 (残機0で自動蘇生)    [R] 炉心 (必殺威力UP)")
           *> out (Label gold 68 286 16 "P   ゲーム再開 (Resume)                    ESC   終了 (Quit)")
      Lost -> card "ORDER UP!" ("Final score    " ++ padInt 1 (score g) "") "ENTER / SPACE : 同じ機体で再出撃"
      Clear -> card "ALL SEAS CLEAR" ("全十海域制覇    SCORE  " ++ padInt 1 (score g) "") "ENTER / SPACE : 再出撃"
      Playing | caution (tick g) ->
        let off = -20 + mod (tick g) 25
        in out (Box 0x341e31 0 128 720 132) *> out (Box coral 0 129 720 2) *> out (Box coral 0 257 720 2)
           *> loopStep off 25 720 (\x -> out (Tri gold (P x 133) (P (x+13) 133) (P (x+4) 139)))
           *> loopStep off 25 720 (\x -> out (Tri gold (P x 246) (P (x+13) 246) (P (x+4) 252)))
           *> out (Label gold 64 146 44 "CAUTION") *> out (Label cream 66 204 19 (cautionTitle zone))
           *> out (Label foam 66 232 13 "予告線（点線・安全通路）を見極めて回避し、SHIFT 集中砲火でフェーズを破壊せよ！")
           *> out (Sprite (flagArt (stage g)) 450 140 180 105)
      Playing | grace g > 110 -> out (Label gold 24 45 16 "復活珠発動！ 無敵復帰 ＆ 全弾消去")
              | overdrive g > 300 -> out (Label gold 24 45 16 "OVERDRIVE 発動！ 超連射 ＆ アイテム吸引")
              | tick g >= vanguardTime && tick g < vanguardTime + 80 ->
                  out (Label coral 24 45 15 "先遣巡洋艦 接近！ 撃破で画面上の全敵弾をスター変換！")
              | energy g >= 100 && pelletsLength (hazards g) >= 65 ->
                  out (Label gold 24 45 13 "ピンチ時は [C] 潮撃波（全弾スター変換） /  [SHIFT+C] 貫通波動砲！")
              | tick g < 90 -> out (Label cream 24 46 18 (stageLabel ++ "   —   " ++ craftName cr))
              | otherwise -> pure ()

newtype DList a = DList { runDList :: [Shape] -> [Shape] }
instance Functor DList where fmap _ (DList f) = DList f
instance Applicative DList where
  {-# INLINE pure #-}; pure _ = DList id
  {-# INLINE (*>) #-}; DList f *> DList g = DList (f . g)
  DList f <*> DList g = DList (f . g)

scene :: Game -> [Shape]
scene g = runDList (renderScene (\s -> DList (s :)) g) []
