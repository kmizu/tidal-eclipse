module Scene (Shape(..), Art(..), scene) where

import Game
import Text.Printf (printf)

type Color = Int
data Art = Ace | Regent | Lancer | Minefish deriving (Eq, Enum, Show)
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

-- Sprites are small drawings in local coordinates.
place :: Point -> [Shape] -> [Shape]
place d@(u,v) = map shift
  where
    shift (Box c x y w h) = Box c (x+u) (y+v) w h
    shift (Oval c x y w h) = Oval c (x+u) (y+v) w h
    shift (Tri c a b e) = Tri c (add a d) (add b d) (add e d)
    shift (Sprite art x y w h) = Sprite art (x+u) (y+v) w h
    shift (Label c x y h s) = Label c (x+u) (y+v) h s

ship :: Game -> [Shape]
ship g =
  [Tri sea (-24,1) (-39-flame,5) (-24,9), Tri foam (-27,2) (-36-flame,5) (-27,8)
  , Sprite Ace (-34) (-25+bobble) 74 44]
  ++ [Tri cream (38,2) (48,4) (38,6) | reload g >= 7]
  ++ concat [place (-22,11-n*12) [Box ink (-6) (-2) 12 6, Box gold (-7) (-1) 9 4,
                                   Tri foam (-7,-1) (-14-flame,1) (-7,3)] | n <- [1..speed g]]
  ++ [Box gold 11 (9+2*n) (12+n*2) 3 | n <- [1..spread g]]
  ++ (if seeker g then [Oval ink (-1) 12 24 8, Box coral 3 14 15 4, Tri gold (17,12) (25,15) (17,19)] else [])
  where
    flame = if focused g then 2 else 3 + mod (tick g) 7
    bobble = mod (div (tick g) 9) 2

cherrySprite :: [Shape]
cherrySprite = [Tri melon (0,-4) (3,-15) (6,-16), Tri melon (4,-12) (9,-18) (13,-17)
              , Oval plum (-8) (-7) 17 16, Oval coral (-7) (-7) 14 13, Oval cream (-4) (-5) 4 3]

monarch :: Foe -> [Shape]
monarch f =
  [Tri sea (79,25) (111+wake,34) (81,36), Tri foam (81,27) (105+wake,33) (81,33)
  , Sprite Regent (-110) (-72) 220 126]
  ++ [Oval gem (x-3) 23 7 4 | x <- [-47,-20,5,30], mod (age f) 46 < 12]
  where
    wake = mod (age f) 9
    gem = case bossPhase f of { Undertow -> gold; Whirlpool -> foam; Eclipse -> coral }

enemy :: Foe -> [Shape]
enemy f = place (pos f) (body ++ [Tri gold (-5,-27) (5,-27) (0,-22) | prize f])
  where
    a = age f
    body = case kind f of
      Squid -> [Sprite Lancer (-30) (-18) (58 + mod (div a 7) 3) 36]
      Puffer -> let swell = max 0 (7 - abs (mod a 78 - 40))
                in [Sprite Minefish (-27-swell) (-20-swell) (55+2*swell) (39+2*swell)]
      Crab -> let reach = if mod a 108 >= 45 && mod a 108 <= 76 then 9 else 0
                  claw y = place (-20-reach,y)
                    [Box sea 0 (-3) (18+reach) 7, Oval plum (-8) (-6) 16 12,
                     Tri coral (-4,-5) (-15,-8) (-10,-1), Tri gold (-4,5) (-14,7) (-9,0)]
              in claw (-12) ++ claw 12 ++
                 [Tri plum (0,-16) (24,-10) (20,12), Oval ink (-20) (-16) 42 34,
                  Oval coral (-19) (-16) 39 28, Oval gold (-16) (-12) 31 17,
                  Box ink (-17) (-7) 24 8, Box foam (-15) (-6) 8 4, Box foam (-3) (-6) 7 4]
      Pudding -> monarch f

dessertEffects :: Foe -> [Shape]
dessertEffects f = maybe [] renderCherry (cherry f) ++ maybe [] renderRay (caramel f)
                ++ concatMap chain (broadsides f)
  where
    chain (Rangefinder gap) =
      [Box foam x (gap+s*28) 6 1 | x <- [18,42..536], s <- [-1,1]]
      ++ [Label foam 28 (gap-9) 13 "PASSAGE"]
    chain (AnchorChain links) = concat [place p [Oval plum (-6) (-6) 13 13,
      Tri gold (0,-6) (5,0) (0,6), Tri cream (0,-6) (-5,0) (0,6)] | p <- links]
    renderCherry c =
      let radius' = 11 + fuse c `div` 3
          marker angle = let radians = fromIntegral angle*pi/4 :: Double
                             u = round (fromIntegral radius'*cos radians)
                             v = round (fromIntegral radius'*sin radians)
                         in Oval gold (u-1) (v-1) 3 3
      in place (landing c) (map marker [0..7 :: Int])
         ++ place (fruit c) (cherrySprite ++ [Oval cream (-5) (-5) 10 10 | fuse c < 30, even (fuse c `div` 4)])
    renderRay r
      | burning r = ribbon coral 8 ++ ribbon gold 5 ++ ribbon cream 2
      | otherwise = [Box gold x (rayHeight r x) 7 2 | x <- [0,13..u]]
                    ++ [Oval gold (u-9) (v-9) 18 18, Oval cream (u-5) (v-5) 10 10]
      where
        (u,v) = nozzle r
        h = rayHeight r 0
        ribbon c width = [Tri c (0,h-width) (u,v-width) (u,v+width),
                          Tri c (0,h-width) (u,v+width) (0,h+width)]

background :: Int -> [Shape]
background t =
  [Box deep 0 0 720 405, Oval 0x49596e 453 60 128 128, Oval 0x937568 462 69 110 110
  , Oval deep 474 63 103 103]
  ++ [Oval sea (mod (i*137-div t 3) 770-24) (58+mod (i*47) 248) s s
      | i <- [1..44], let s = 2+mod i 4]
  ++ concat [place (mod (i*125-div t 2) 875-90, 319)
      [Tri sea (-65,19) (12,-h) (76,19), Tri 0x35798a (-7,12-h) (12,-h) (29,14-h)]
      | i <- [0..6], let h = 23+mod (i*37) 49]
  ++ [Box sea 0 336 720 34, Box foam 0 338 720 2]
  ++ [Box 0x468d94 (mod (i*79-t) 790-42) (345+mod i 3*6) 39 2 | i <- [0..19]]

scene :: Game -> [Shape]
scene g = background (tick g) ++ world ++ hud ++ overlay
  where
    spoon f = case scoop f of
      Just (Mark y) -> [Box gold x (y-1) 10 2 | x <- [mod (tick g) 20, mod (tick g) 20+20..719]]
        ++ [Label gold 19 (y-23) 16 "SPOON INCOMING!"]
      Just (Sweep (x,y)) -> [Box foam (x+20) (y-5) (720-x) 10, Oval cream x (y-14) 41 28,
                             Oval foam (x+4) (y-10) 31 18]
      Nothing -> []
    world = concatMap spoon (foes g) ++ concatMap dessertEffects (foes g) ++ concatMap enemy (foes g)
      ++ concat [place p [Oval plum (-10) (-8) 20 16, Oval gold (-9) (-8) 18 13, Box cream (-2) (-6) 4 9]
                | p <- capsules g]
      ++ [Box foam (x-6) (y-2) 13 4 | Shot (x,y) _ <- shots g]
      ++ concat [place (x,y) [Tri gold (-4,-2) (-12,0) (-4,2), Oval cream (-5) (-3) 13 6,
                              Box coral 1 (-2) 5 4] | Shot (x,y) _ <- missiles g]
      ++ concat [place q [Tri sea (-6,-2) (-12,-7) (1,0), Oval ink (-10) (-6) 22 14,
                          Oval gold (-9) (-6) 20 11, Oval foam (-4) (-5) 10 7, Box cream 6 (-1) 8 3]
                 | q <- escorts g]
      ++ concat [place q [Oval gold (dx*r-2) (dy*r-2) 5 5 | (dx,dy) <- [(1,0),(-1,0),(0,1),(0,-1),(1,1),(-1,-1)]]
                | (q,n) <- sparks g, let r = 18-n]
      ++ place (pilot g) ((if shield g then [Oval foam (-25) (-24) 51 46, Oval deep (-22) (-21) 45 40] else [])
           ++ if mod (div (grace g) 5) 2 == 0 then ship g else [])
      ++ concatMap pellet (hazards g)
      ++ (if focused g then place (pilot g)
           [Oval ink (-5) (-5) 11 11, Oval cream (-coreRadius) (-coreRadius) (2*coreRadius+1) (2*coreRadius+1)]
          else [])
    pellet b@(Pellet style _ _) = place (pelletAt b)
      [Oval ink (-5) (-5) 11 11, Oval rim (-4) (-4) 9 9, Oval cream (-2) (-2) 5 5]
      where rim = case style of { Needle -> 0xff567e; Pearl -> 0x71c7ff; Ember -> gold }
    hud = [Box ink 0 0 720 40, Box melon 0 38 (min 720 (div (tick g*720) bossTime)) 2
          , Label cream 16 8 20 (printf "SCORE  %06d" (score g))
          , Label gold 588 8 20 ("LIVES  " ++ show (lives g))
          , Box ink 0 368 720 37, Label foam 14 378 14 "CAPSULE"]
       ++ concat [let x = 90+(n-1)*108; active = gauge g == n
                  in [Box (if active then gold else deep) x 374 104 25,
                      Label (if active then ink else cream) (x+7) 378 15 name]
                 | (n,name) <- [(1,"SPEED  "++show (speed g)),(2,"SPREAD  "++show (spread g)),
                     (3,if shield g then "SHIELD  ON" else "SHIELD"),(4,"OPTION  "++show (options g)),
                     (5,if seeker g then "SEEKER  ON" else "SEEKER")]]
       ++ [Label foam 635 378 15 "X  EQUIP"]
       ++ case filter ((== Pudding) . kind) (foes g) of
            f:_ -> [Label cream 248 11 14 (patternName (bossPhase f))
                   , Box sea 377 16 116 6, Box coral 377 16 (div (hp f*116) bossHealth) 6]
            [] -> [Label foam 269 10 16 "01   /   KUROSHIO"]
    patternName Undertow = "I   /   UNDERTOW"
    patternName Whirlpool = "II   /   WHIRLPOOL"
    patternName Eclipse = "III   /   ECLIPSE"
    card heading detail foot =
      [Box sea 129 101 469 207, Box ink 122 94 469 207, Box melon 122 94 469 4
      , Label gold 150 110 22 "潮蝕    /    KUROSHIO"
      , Label cream 148 140 46 heading, Label foam 150 206 18 detail
      , Label gold 150 254 20 foot]
    overlay = case phase g of
      Title -> [Box ink 60 86 600 222, Box gold 60 86 600 3, Sprite Ace 449 121 184 108,
                Label gold 85 107 19 "潮蝕    /    KUROSHIO", Label cream 83 145 46 "TIDAL ECLIPSE",
                Label gold 85 222 20 "ENTER / SPACE     Launch & fire",
                Label foam 85 270 15 "ARROWS  Move     SHIFT  Focus     X  Equip     P  Pause"]
      Paused -> card "ON A BREAK" "Your order is on hold." "P   /   Resume"
      Lost -> card "ORDER UP!" ("Final score    " ++ show (score g)) "ENTER   /   Try again"
      Clear -> card "BON APPETIT!" ("Royal Pudding served!    Score  " ++ show (score g)) "ENTER   /   Fly again"
      Playing | caution (tick g) ->
        [Box 0x341e31 0 128 720 132, Box coral 0 129 720 2, Box coral 0 257 720 2]
        ++ [Tri gold (x,y) (x+13,y) (x+4,y+6) | y <- [133,246], x <- [-20+mod (tick g) 25,5+mod (tick g) 25..720]]
        ++ [Label gold 64 149 48 "CAUTION", Label cream 66 209 20 "御膳旗艦   /   CARAMEL REGENT",
            Sprite Regent 450 140 180 105]
      Playing -> []
