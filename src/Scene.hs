module Scene (Shape(..), Art(..), scene) where

import Game
import Campaign
import Text.Printf (printf)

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
      Admiral n -> [Sprite (flagArt n) (-102) (-60) 204 120]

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

landmark :: Int -> Int -> [Shape]
landmark sector t = concat [place (mod (i*224-t `div` 3) 896-80,334) silhouette | i <- [0..3]]
  where
    c = tide (route sector)
    silhouette = case sector of
      2 -> [Box c 7 (-66) 5 66, Box c 43 (-66) 5 66, Box c 0 (-71) 55 6, Box c 3 (-59) 49 4]
      3 -> [Tri c (-8,0) (10,-59) (26,0), Oval foam 6 (-60) 7 4]
      4 -> [Box c 5 (-30) 6 30, Tri c (9,-13) (-13,-31) (7,-22), Tri c (9,-23) (27,-48) (11,-35)]
      5 -> [Tri c (0,0) (22,-88) (37,0), Tri c (26,0) (52,-51) (48,0)]
      6 -> [Box c 0 (-31) 60 31, Box c 3 (-73) 9 50, Box c 43 (-61) 7 45, Tri c (16,-31) (34,-46) (35,-31)]
      7 -> [Tri c (0,-9) (42,-81) (42,-9), Box c 43 (-84) 3 84, Tri c (46,-11) (46,-66) (68,-11)]
      8 -> [Tri c (-21,0) (7,-48) (24,0), Tri c (10,0) (54,-78) (67,0)]
      9 -> [Tri c (-30,0) (20,-71) (85,0), Oval coral 15 (-73) 12 4]
      10 -> [Tri c (-26,0) (-8,-81) (5,0), Tri c (0,0) (25,-113) (43,0), Oval plum 16 (-80) 13 8]
      _ -> []

background :: Int -> Int -> [Shape]
background sector t =
  [Box (sky zone) 0 0 720 405, Oval 0x49596e 453 60 128 128, Oval 0x937568 462 69 110 110
  , Oval (sky zone) 474 63 103 103]
  ++ [Oval sea (mod (i*137-div t 3) 770-24) (58+mod (i*47) 248) s s
      | i <- [1..44], let s = 2+mod i 4]
  ++ concat [place (mod (i*125-div t 2) 875-90, 319)
      [Tri (tide zone) (-65,19) (12,-h) (76,19), Tri 0x35798a (-7,12-h) (12,-h) (29,14-h)]
      | i <- [0..6], let h = 23+mod (i*37) 49]
  ++ landmark sector t
  ++ [Box (tide zone) 0 336 720 34, Box foam 0 338 720 2]
  ++ [Box 0x468d94 (mod (i*79-t) 790-42) (345+mod i 3*6) 39 2 | i <- [0..19]]
  where zone = route sector

scene :: Game -> [Shape]
scene g = background (stage g) (tick g) ++ world ++ hud ++ overlay
  where
    zone = route (stage g)
    stageLabel = printf "%02d / %02d   %s" (stage g) finalStage (waters zone)
    spoon f = case scoop f of
      Just (Mark y) -> [Box gold x (y-1) 10 2 | x <- [mod (tick g) 20, mod (tick g) 20+20..719]]
        ++ [Label gold 19 (y-23) 16 "SPOON INCOMING!"]
      Just (Sweep (x,y)) -> [Box foam (x+20) (y-5) (720-x) 10, Oval cream x (y-14) 41 28,
                             Oval foam (x+4) (y-10) 31 18]
      Nothing -> []
    world = concatMap spoon (foes g) ++ concatMap dessertEffects (foes g) ++ concatMap enemy (foes g)
      ++ concat [place q [Oval ink (-13) (-13) 27 27, Oval gold (-11) (-11) 23 23, Oval deep (-8) (-8) 17 17,
                         Label cream (-5) (-8) 14 (case item of { Repair -> "+"; PearlCharm -> "P"; Reactor -> "R" })]
                | (item,q) <- cargo g]
      ++ (if lance g > 0 then let (x,y) = pilot g in [Box sea x (y-9) (720-x) 18,
              Box foam x (y-5) (720-x) 10, Box cream x (y-1) (720-x) 3] else [])
      ++ [Oval foam (x-4) (y-4) 8 8 | surge g > 0, i <- [0..63 :: Int],
            let a = fromIntegral i*pi/32 :: Double
                r = fromIntegral (36-surge g)*16
                (x,y) = add (pilot g) (round (r*cos a),round (r*sin a))]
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
          , Label gold 541 8 17 (printf "LIFE %d   復活珠 %d" (lives g) (charms g))
          , Box ink 0 368 720 37, Label foam 14 378 14 "CAPSULE"]
       ++ concat [let x = 90+(n-1)*108; active = gauge g == n
                  in [Box (if active then gold else deep) x 374 104 25,
                      Label (if active then ink else cream) (x+7) 378 15 name]
                 | (n,name) <- [(1,"SPEED  "++show (speed g)),(2,"SPREAD  "++show (spread g)),
                     (3,if shield g then "SHIELD  ON" else "SHIELD"),(4,"OPTION  "++show (options g)),
                     (5,if seeker g then "SEEKER  ON" else "SEEKER")]]
       ++ [Label foam 635 378 15 "X  EQUIP"]
       ++ [Label foam 172 11 14 (printf "C %03d%%" (energy g)), Label cream 242 10 16 stageLabel]
       ++ case filter isBoss (foes g) of
            f:_ -> [Label cream 409 4 12 (patternName (bossPhase f))
                   , Box sea 407 22 105 5, Box coral 407 22 (div (hp f*105) (hull f)) 5]
            [] -> []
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
                Label cream 85 254 15 "C  潮撃波     SHIFT + C  波動砲",
                Label foam 85 278 14 "ARROWS  Move     SHIFT  Focus     X  Equip     P  Pause"]
      Port -> [Box ink 70 86 580 216, Box gold 70 86 580 3, Label gold 94 102 20 (stageLabel ++ "   CLEAR"),
               Label cream 94 134 26 "補給港   /   装備を選んで次の海域へ",
               Label foam 94 183 17 "1   船体修理   +3 LIFE     /     Space でも選択",
               Label foam 94 210 17 (printf "2   復活珠       %d / 3  個     +1 LIFE" (charms g)),
               Label foam 94 237 17 (printf "3   炉心強化   Lv.%d / 5     +1 LIFE" (reactor g)),
               Label gold 94 274 15 ("NEXT   /   " ++ waters (route (stage g+1)))]
      Paused -> card "ON A BREAK" "Your order is on hold." "P   /   Resume"
      Lost -> card "ORDER UP!" ("Final score    " ++ show (score g)) "ENTER   /   Try again"
      Clear -> card "ALL SEAS CLEAR" ("全十海域制覇    SCORE  " ++ show (score g)) "ENTER   /   Fly again"
      Playing | caution (tick g) ->
        [Box 0x341e31 0 128 720 132, Box coral 0 129 720 2, Box coral 0 257 720 2]
        ++ [Tri gold (x,y) (x+13,y) (x+4,y+6) | y <- [133,246], x <- [-20+mod (tick g) 25,5+mod (tick g) 25..720]]
        ++ [Label gold 64 149 48 "CAUTION", Label cream 66 209 20 ("敵旗艦   /   " ++ flagship zone),
            Sprite (flagArt (stage g)) 450 140 180 105]
      Playing | grace g > 110 -> [Label gold 26 45 17 "復活珠発動   /   REVIVE"]
              | tick g < 80 -> [Label cream 24 47 19 stageLabel]
              | otherwise -> []
