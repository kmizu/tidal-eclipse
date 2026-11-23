{-# LANGUAGE StrictData #-}
module Game where

import Data.List (foldl')

data Phase = Title | Playing | Paused | Lost | Clear deriving (Eq, Show)
data Input = Input { horizontal, vertical :: Int, firing, upgrade, confirm, pause, focus :: Bool }
  deriving (Eq, Show)
idle :: Input
idle = Input 0 0 False False False False False

type Point = (Int, Int)
data Kind = Squid | Puffer | Crab | Pudding deriving (Eq, Show)
data Foe = Foe { kind :: Kind, pos :: Point, lane, age, hp :: Int, prize :: Bool }
  deriving (Eq, Show)
data Shot = Shot Point Point deriving (Eq, Show)
data Pattern = Needle | Pearl | Ember deriving (Eq, Show)
-- Subpixel positions preserve the evenly spaced angles of rings and fans.
data Pellet = Pellet Pattern Point Point deriving (Eq, Show)

data Cue = Gun | Rocket | Detonate | Damage | Collect | Install | Cannon | Rupture
  deriving (Eq, Enum, Show)

pelletScale :: Int
pelletScale = 256

pelletAt :: Pellet -> Point
pelletAt (Pellet _ (x,y) _) = (div x pelletScale, div y pelletScale)

pelletRadius, coreRadius :: Int
pelletRadius = 3
coreRadius = 3

data Game = Game
  { phase :: Phase, tick :: Int, pilot :: Point, lives, grace, score :: Int
  , gauge, speed, spread :: Int, shield :: Bool, reload :: Int
  , foes :: [Foe], shots :: [Shot], hazards :: [Pellet], capsules :: [Point]
  , focused :: Bool, options :: Int, seeker :: Bool, missileWait :: Int
  , trail :: [Point], missiles :: [Shot]
  , sparks :: [(Point, Int)]
  , effects :: [Cue]
  } deriving (Eq, Show)

initial :: Game
initial = Game Title 0 (100,204) 3 0 0 0 0 0 False 0 [] [] [] [] False 0 False 0 [] [] [] []

-- One deterministic 1/60-second transition. Action buttons are rising edges.
step :: Input -> Game -> Game
step i g = case phase g of
  Title | confirm i -> start
  Lost  | confirm i -> start
  Clear | confirm i -> start
  Paused | pause i -> g { phase = Playing }
  Playing | pause i -> g { phase = Paused }
          | otherwise -> advance i g
  _ -> g
  where start = initial { phase = Playing }

clamp :: Int -> Int -> Int -> Int
clamp lo hi = max lo . min hi

add :: Point -> Point -> Point
add (x,y) (u,v) = (x+u,y+v)

near :: Int -> Point -> Point -> Bool
near r (x,y) (u,v) = (x-u)*(x-u) + (y-v)*(y-v) <= r*r

radius :: Kind -> Int
radius Squid = 17
radius Puffer = 20
radius Crab = 21
radius Pudding = 55

equip :: Game -> Game
equip g = case gauge g of
  1 -> g { gauge = 0, speed = min 2 (speed g + 1) }
  2 -> g { gauge = 0, spread = min 2 (spread g + 1) }
  3 -> g { gauge = 0, shield = True }
  4 -> g { gauge = 0, options = min 2 (options g+1) }
  5 -> g { gauge = 0, seeker = True }
  _ -> g

bossTime :: Int
bossTime = 2340

caution :: Int -> Bool
caution t = t >= bossTime-150 && t < bossTime

-- The escorts fan out during normal flight and tuck in for focused fire.
escorts :: Game -> [Point]
escorts g = [add q (-12,side * if focused g then 12 else 25)
            | (i,side) <- take (options g) [(10,-1),(20,1)]
            , let q = case drop i (trail g) of { h:_ -> h; [] -> pilot g }]

bossHealth :: Int
bossHealth = 150

data BossPhase = Undertow | Whirlpool | Eclipse deriving (Eq, Show)

bossPhase :: Foe -> BossPhase
bossPhase f
  | hp f > 2 * bossHealth `div` 3 = Undertow
  | hp f > bossHealth `div` 3 = Whirlpool
  | otherwise = Eclipse

data Scoop = Mark Int | Sweep Point deriving (Eq, Show)

-- Each 300-tick phrase pairs the normal health-based pattern with one dessert attack.
data Dessert = Spoon | Blossom | Brulee deriving (Eq, Show)

dessert :: Int -> Dessert
dessert a = case (a `div` 300) `mod` 3 of
  0 -> Spoon
  1 -> Blossom
  _ -> Brulee

bob :: Int -> Int
bob a = round (93 * sin (fromIntegral a / 63 :: Double))

bossHeight :: Int -> Int -> Int
bossHeight center a
  | dessert a == Brulee && frame >= 110 && frame < 240 =
      let locked = bob (a-frame+110)
          release = clamp 0 30 (frame-210)
      in center + ((30-release)*locked + release*bob a) `div` 30
  | otherwise = center + bob a
  where frame = mod a 300

-- Lock the height at the start of the wind-up. The spoon enters from the right.
scoop :: Foe -> Maybe Scoop
scoop f
  | kind f /= Pudding || dessert (age f) /= Spoon || frame < 160 = Nothing
  | frame < 220 = Just (Mark height)
  | otherwise = Just (Sweep (720 - 22 * min (frame-220) (299-frame), height))
  where
    frame = mod (age f) 300
    lockAge = age f - frame + 160
    height = bossHeight (lane f) lockAge

data Cherry = Cherry { fruit :: Point, landing :: Point, fuse :: Int } deriving (Eq, Show)

cherry :: Foe -> Maybe Cherry
cherry f
  | kind f /= Pudding || dessert a /= Blossom || elapsed < 0 || elapsed > 96 = Nothing
  | otherwise = Just (Cherry (x,y) (tx,ty) (96-elapsed))
  where
    a = age f
    elapsed = mod a 300 - 110
    u = min 64 elapsed
    sx = fst (pos f)
    sy = bossHeight (lane f) (a-elapsed) - 50
    tx = 220 + mod (a `div` 300 * 71) 160
    ty = 141 + mod (a `div` 300 * 47) 110
    x = sx + (tx-sx)*u `div` 64
    y = sy + (ty-sy)*u `div` 64 - u*(64-u) `div` 18

blossom :: Point -> [Pellet]
blossom p = [emit style p velocity (petal + offset)
            | n <- [0..7 :: Int], let petal = fromIntegral n*pi/4
            , (style,velocity,offset) <- [(Needle,2.9,0),(Ember,2.15,-0.11),(Ember,2.15,0.11)]]

data Ray = Ray { nozzle :: Point, raySlope :: Int, burning :: Bool } deriving (Eq, Show)

caramel :: Foe -> Maybe Ray
caramel f
  | kind f /= Pudding || dessert a /= Brulee || frame < 110 || frame >= 210 = Nothing
  | otherwise = Just (Ray (add (pos f) (-43,10)) slope (frame >= 175))
  where
    a = age f
    frame = mod a 300
    slope = if snd (pos f) > 202 then 1 else -1

rayHeight :: Ray -> Int -> Int
rayHeight r x = let (u,v) = nozzle r in v + (x-u)*raySlope r `div` 4

inRay :: Point -> Ray -> Bool
inRay (x,y) r = burning r && x <= fst (nozzle r) && abs (y-rayHeight r x) <= 7+coreRadius

inScoop :: Point -> Foe -> Bool
inScoop (x,y) f = case scoop f of
  Just (Sweep (tip,h)) -> near 16 (x,y) (tip+16,h) || (x >= tip+16 && abs (y-h) <= 7)
  _ -> False

-- Each anchor chain unfolds from the bow, leaving a 58-pixel passage.
-- Both the warning and the moving chain use the same row coordinates.
data Broadside = Rangefinder Int | AnchorChain [Point] deriving (Eq, Show)

broadsides :: Foe -> [Broadside]
broadsides f
  | kind f /= Pudding = []
  | otherwise = concatMap salvo [(90,146),(178,258)]
  where
    salvo (start,gap)
      | elapsed >= -48 && elapsed < 0 = [Rangefinder gap]
      | elapsed < 0 || elapsed > 146 = []
      | otherwise = [AnchorChain [(x,origin+(row-origin)*opening `div` 28)
                                 | row <- [48,60..360], abs (row-gap) > 29]]
      where
        elapsed = age f-start
        opening = min 28 elapsed
        x = 545-elapsed*4
        origin = bossHeight (lane f) start + 16

inChain :: Point -> Broadside -> Bool
inChain _ (Rangefinder _) = False
inChain p (AnchorChain links) = any (near (5+coreRadius) p) links

advanceMissile :: [Foe] -> Shot -> Shot
advanceMissile fs (Shot q@(x,y) (_,vy)) = Shot (add q v) v
  where
    targets = [(u-x + abs (h-y),h) | f <- fs, let (u,h) = pos f, u >= x]
    dy = case targets of
      [] -> vy - signum vy
      _ -> clamp (-4) 4 (vy + signum (snd (minimum targets)-y))
    v = (7,dy)

wave :: Int -> [Foe]
wave t
  | t == bossTime = [Foe Pudding (775,205) 205 0 bossHealth False]
  | t >= bossTime || caution t || t < 36 || slot >= 4 || offset /= 0 = []
  | otherwise = [Foe k (748,y) y (slot*7) health (slot == 2 || slot == 0)]
  where
    (group,within) = divMod (t-36) 174
    (slot,offset) = divMod within 23
    k | mod group 4 == 2 && even slot = Crab
      | mod group 3 == 1 = Puffer
      | otherwise = Squid
    health = case k of { Crab -> 5; Puffer -> 3; _ -> 1 }
    y = 100 + mod (group*73) 170

moveFoe :: Foe -> Foe
moveFoe f = f { pos = (nx, ny), age = a }
  where
    a = age f + 1
    x = fst (pos f)
    drift amp freq = lane f + round (amp * sin (fromIntegral a / freq :: Double))
    (nx,ny) = case kind f of
      Squid -> (x-3, drift 41 23)
      Puffer -> (x-2, drift 50 39)
      Crab -> (x - (if mod a 108 < 48 then 4 else 1), drift 62 43)
      Pudding -> (max 610 (x-2), bossHeight (lane f) a)

emit :: Pattern -> Point -> Double -> Double -> Pellet
emit style (x,y) velocity angle =
  Pellet style (x*pelletScale,y*pelletScale) (component cos, component sin)
  where
    component trig = round (fromIntegral pelletScale * velocity * trig angle)

volley :: Int -> Point -> Foe -> [Pellet]
volley t p@(px,py) f
  -- Let enemies enter and keep a small safe zone around their muzzle.
  | x > 706 || x < 18 || near 54 p muzzle = []
  | otherwise = case kind f of
      Squid | mod a 90 == 34 -> fan Needle 2.8 aim (if late then 2 else 1) 0.18
      Puffer | mod a 78 == 43 -> ring Pearl 2.1 (if late then 18 else 14) (fromIntegral a*0.025)
             | late && mod a 78 == 66 -> fan Needle 3.3 aim 1 0.14
      Crab | mod a 108 `elem` [52,64,76] ->
        [emit Ember (add muzzle (0,s*12)) 3.3 (pi+fromIntegral s*0.13) | s <- [-1,1]]
      Pudding | a > 75 -> bossPattern (bossPhase f)
      _ -> []
  where
    late = t >= bossTime `div` 2
    a = age f
    muzzle@(x,y) = add (pos f) (if kind f == Pudding then -65 else -14,0)
    aim = atan2 (fromIntegral (py-y)) (fromIntegral (px-x))
    fan :: Pattern -> Double -> Double -> Int -> Double -> [Pellet]
    fan style v center sides gap =
      [emit style muzzle v (center + fromIntegral n*gap) | n <- [-sides..sides]]
    ring :: Pattern -> Double -> Int -> Double -> [Pellet]
    ring style v count angle = [emit style muzzle v (angle + 2*pi*fromIntegral n/fromIntegral count)
                               | n <- [0..count-1]]
    pulse period offset attack = if mod a period == offset then attack else []
    twist = 0.085 * fromIntegral a
    bossPattern Undertow =
      pulse 46 0 (fan Needle 3.3 aim 4 0.12)
      ++ pulse 72 20 (ring Pearl 2.0 24 twist)
    bossPattern Whirlpool =
      pulse 9 0 (ring Pearl 2.45 5 twist)
      ++ pulse 83 38 (fan Needle 3.5 aim 3 0.11)
    bossPattern Eclipse =
      pulse 22 0 (ring Ember 2.55 13 twist)
      ++ pulse 22 11 (ring Pearl 2.05 13 (-twist))
      ++ pulse 92 32 (fan Needle 3.6 aim 2 0.14)

movePellets :: [Pellet] -> [Pellet]
movePellets ps = [next | Pellet k q v <- ps, let next = Pellet k (add q v) v,
                  let (x,y) = pelletAt next, x >= -5, x <= 725, y >= 36, y <= 371]

moveShots :: [Shot] -> [Shot]
moveShots ss = [Shot p v | Shot q v <- ss, let p@(x,y) = add q v,
                          x >= -10, x <= 750, y >= 38, y <= 372]

resolve :: ([Foe], [Shot], [Foe]) -> Shot -> ([Foe], [Shot], [Foe])
resolve (fs, live, dead) s@(Shot p _) =
  case break (\f -> near (radius (kind f)) p (pos f)) fs of
    (_, []) -> (fs, s:live, dead)
    (pre, f:post)
      | hp f == 1 -> (pre ++ post, live, f:dead)
      | otherwise -> (pre ++ (f { hp = hp f-1 }:post), live, dead)

advance :: Input -> Game -> Game
advance i before = result
  where
    g = if upgrade i then equip before else before
    t = tick g + 1
    (x,y) = pilot g
    motion = if focus i then 1 else 3 + speed g
    p = (clamp 20 696 (x + horizontal i*motion), clamp 58 346 (y + vertical i*motion))
    shoot = firing i && reload g == 0
    angles = case spread g of { 0 -> [0]; 1 -> [-1,0]; _ -> [-1,0,1] }
    formation = g { pilot = p, focused = focus i, trail = take 21 (p:trail g) }
    fired = [Shot (add p (19,0)) (9,dy) | shoot, dy <- angles]
         ++ [Shot (add q (8,0)) (9,0) | shoot, q <- escorts formation]
    incoming = if caution t then [] else filter ((> -50) . fst . pos) (map moveFoe (foes g) ++ wave t)
    (afterShots,bullets,shotKills) = foldl' resolve (incoming,[],[]) (moveShots (fired ++ shots g))
    launch = firing i && seeker g && missileWait g == 0
    torpedoes = map (advanceMissile afterShots) ([Shot (add p (0,10)) (7,1) | launch] ++ missiles g)
    onScreen (Shot (u,v) _) = u < 740 && v >= 38 && v <= 368
    (alive,rockets,dead) = foldl' resolve (afterShots,[],shotKills) (filter onScreen torpedoes)
    fruitAttacks = [c | f <- alive, Just c <- [cherry f]]
    hostile = if caution t then [] else movePellets (hazards g) ++ concatMap (volley t p) alive
              ++ concat [blossom (fruit c) | c <- fruitAttacks, fuse c == 0]
    driftCapsule q@(cx,cy)
      | focus i && near 84 p q = (cx+4*signum (fst p-cx),cy+4*signum (snd p-cy))
      | otherwise = (cx-2,cy)
    drops = [driftCapsule q | q <- capsules g, fst q > -15] ++ map pos (filter prize dead)
    collected = length (filter (near 24 p) drops)
    hurt = grace g == 0 && (any (near (coreRadius+pelletRadius) p . pelletAt) hostile
           || any (near (7+coreRadius) p . fruit) fruitAttacks
           || any (\f -> near (radius (kind f)+coreRadius) p (pos f) || inScoop p f
                        || maybe False (inRay p) (caramel f) || any (inChain p) (broadsides f)) alive)
    life = lives g - fromEnum (hurt && not (shield g))
    won = any ((== Pudding) . kind) dead
    points f = case kind f of { Squid -> 100; Puffer -> 250; Crab -> 400; Pudding -> 5000 }
    result = formation
      { phase = if won then Clear else if life == 0 then Lost else Playing
      , tick = t, pilot = p, lives = life
      , grace = if hurt then 110 else max 0 (grace g-1)
      , shield = shield g && not hurt
      , gauge = if collected == 0 then gauge g else 1 + mod (gauge g+collected-1) 5
      , score = score g + 50*collected + sum (map points dead)
      , reload = if shoot then 8 else max 0 (reload g-1)
      , foes = alive, shots = bullets, hazards = hostile, missiles = rockets
      , missileWait = if launch then 29 else max 0 (missileWait g-1)
      , capsules = filter (not . near 24 p) drops
      , sparks = [(q,n-1) | (q,n) <- sparks g, n > 1] ++ [(pos f,14) | f <- dead]
      , effects = [Gun | shoot] ++ [Rocket | launch] ++ [Detonate | not won && not (null dead)]
               ++ [Damage | hurt] ++ [Collect | collected > 0] ++ [Install | gauge before /= gauge g]
               ++ [Cannon | any specialBeat alive] ++ [Rupture | won]
      }
    specialBeat f = kind f == Pudding && (age f `elem` [90,178] || case dessert (age f) of
      Spoon -> mod (age f) 300 == 220
      Blossom -> mod (age f) 300 == 206
      Brulee -> mod (age f) 300 == 175)
