{-# LANGUAGE StrictData #-}
module Game where

import Data.List (foldl')
import Campaign

data Phase = Title | Playing | Paused | Port | Lost | Clear deriving (Eq, Show)
data Supply = Repair | PearlCharm | Reactor deriving (Eq, Show)
data Input = Input { horizontal, vertical :: Int, firing, upgrade, confirm, pause, focus, special :: Bool,
                     supply :: Maybe Supply }
  deriving (Eq, Show)
idle :: Input
idle = Input 0 0 False False False False False False Nothing

type Point = (Int, Int)
data Kind = Squid | Puffer | Crab | Pudding | Admiral Int deriving (Eq, Show)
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
  , stage, charms, reactor, energy, surge, lance :: Int
  , cargo :: [(Supply,Point)]
  } deriving (Eq, Show)

initial :: Game
initial = Game
  { phase = Title, tick = 0, pilot = (100,204), lives = 3, grace = 0, score = 0
  , gauge = 0, speed = 0, spread = 0, shield = False, reload = 0
  , foes = [], shots = [], hazards = [], capsules = [], focused = False
  , options = 0, seeker = False, missileWait = 0, trail = [], missiles = [], sparks = [], effects = []
  , stage = 1, charms = 1, reactor = 1, energy = 100, surge = 0, lance = 0, cargo = [] }

-- One deterministic 1/60-second transition. Action buttons are rising edges.
step :: Input -> Game -> Game
step i g = case phase g of
  Title | confirm i -> start
  Lost  | confirm i -> start
  Clear | confirm i -> start
  Port | Just item <- supply i -> resupply item g
       | confirm i -> resupply Repair g
  Paused | pause i -> g { phase = Playing }
  Playing | pause i -> g { phase = Paused }
          | otherwise -> advance i g
  _ -> g
  where start = initial { phase = Playing }

resupply :: Supply -> Game -> Game
resupply item g = initial
  { phase = Playing, stage = stage g + 1, score = score g, lives = min 6 (lives g + if item == Repair then 3 else 1)
  , charms = min 3 (charms g + fromEnum (item == PearlCharm))
  , reactor = min 5 (reactor g + fromEnum (item == Reactor))
  , speed = speed g, spread = spread g, options = options g, shield = shield g, seeker = seeker g
  , gauge = gauge g, grace = 90 }

isBoss :: Foe -> Bool
isBoss f = case kind f of { Pudding -> True; Admiral _ -> True; _ -> False }

maxHull :: Int -> Int
maxHull n = bossHealth + (n-1)*24

hull :: Foe -> Int
hull f = case kind f of { Admiral n -> maxHull n; _ -> bossHealth }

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
radius (Admiral _) = 52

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
  | hp f > 2 * hull f `div` 3 = Undertow
  | hp f > hull f `div` 3 = Whirlpool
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

wave :: Int -> Int -> [Foe]
wave n t
  | t == bossTime = [Foe flagshipKind (775,205) 205 0 (maxHull n) False]
  | t >= bossTime || caution t || t < 36 || slot >= count || offset /= 0 = []
  | otherwise = [Foe k (748,y) y (slot*7) health (slot == 2 || slot == 0)]
  where
    flagshipKind = if n == 1 then Pudding else Admiral n
    (group,within) = divMod (t-36) (174-4*(n-1))
    (slot,offset) = divMod within (23-(n-1) `div` 3)
    count = if n >= 6 then 5 else 4
    script = orders (route n)
    formation = script !! mod group (length script)
    k | n > 1 && formation == Battery && even slot = Crab
      | n > 1 && formation == Convoy && slot == 1 = Puffer
      | mod group 4 == 2 && even slot = Crab
      | mod group 3 == 1 = Puffer
      | otherwise = Squid
    health = (n-1) `div` 3 + case k of { Crab -> 5; Puffer -> 3; _ -> 1 }
    base = 100 + mod (group*73 + (n-1)*29) 170
    y | n == 1 = base
      | otherwise = case formation of
          Pincer -> if even slot then 108 else 290
          Dive -> 100 + mod (slot*33 + group*27) 170
          Battery -> if even slot then base else 390-base
          Convoy -> base + (slot-2)*7
          Line -> base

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
      Admiral n -> (max 590 (x-3), drift (62+fromIntegral n*2) (66-fromIntegral n*2))

emit :: Pattern -> Point -> Double -> Double -> Pellet
emit style (x,y) velocity angle =
  Pellet style (x*pelletScale,y*pelletScale) (component cos, component sin)
  where
    component trig = round (fromIntegral pelletScale * velocity * trig angle)

volley :: Int -> Int -> Point -> Foe -> [Pellet]
volley n t p@(px,py) f
  -- Let enemies enter and keep a small safe zone around their muzzle.
  | x > 706 || x < 18 || near 54 p muzzle = []
  | otherwise = case kind f of
      Squid | mod a (90-rank*2) == 34 -> fan Needle (2.8+boost) aim (if late then 2 else 1) 0.18
      Puffer | mod a (78-rank) == 43 -> ring Pearl (2.1+boost) (if late then 18+rank else 14+rank) (fromIntegral a*0.025)
             | late && mod a 78 == 66 -> fan Needle 3.3 aim 1 0.14
      Crab | mod a 108 `elem` [52,64,76] ->
        [emit Ember (add muzzle (0,s*12)) 3.3 (pi+fromIntegral s*0.13) | s <- [-1,1]]
      Pudding | a > 75 -> bossPattern (bossPhase f)
      Admiral level | a > 75 -> signature level ++ pressure
      _ -> []
  where
    late = t >= bossTime `div` 2
    rank = n-1
    boost = fromIntegral rank*0.07
    a = age f
    muzzle@(x,y) = add (pos f) (if isBoss f then -65 else -14,0)
    aim = atan2 (fromIntegral (py-y)) (fromIntegral (px-x))
    fan :: Pattern -> Double -> Double -> Int -> Double -> [Pellet]
    fan style v center sides gap =
      [emit style muzzle v (center + fromIntegral ray*gap) | ray <- [-sides..sides]]
    ring :: Pattern -> Double -> Int -> Double -> [Pellet]
    ring style v count angle = [emit style muzzle v (angle + 2*pi*fromIntegral ray/fromIntegral count)
                               | ray <- [0..count-1]]
    pulse period offset attack = if mod a period == offset then attack else []
    twist = 0.085 * fromIntegral a
    -- Each commander has a different recurring phrase. Damage adds a second voice.
    signature level = case level of
      2 -> pulse 68 0 (fan Needle 3.5 (aim-0.17) 2 0.09) ++ pulse 68 16 (fan Needle 3.5 (aim+0.17) 2 0.09)
      3 -> pulse 9 0 (ring Pearl 2.3 4 twist)
      4 -> concat [pulse 88 beat (fan Ember 3.8 aim 2 0.16) | beat <- [0,11,22]]
      5 -> pulse 38 0 (ring Pearl 2.0 18 twist ++ ring Needle 2.9 9 (-twist))
      6 -> pulse 42 0 (fan Ember 3.4 (pi+0.26*sin twist) 6 0.10)
      7 -> pulse 8 0 (fan Pearl 3.2 (pi+0.55*sin (fromIntegral a/21)) 2 0.10)
      8 -> pulse 62 0 (fan Pearl 4.4 aim 4 0.13) ++ pulse 62 22 (ring Needle 2.0 18 twist)
      9 -> pulse 12 0 (ring Ember 2.8 7 twist) ++ pulse 60 30 (fan Needle 4.1 aim 4 0.13)
      _ -> pulse 15 0 (ring Pearl 2.6 8 twist ++ ring Ember 2.0 6 (-twist))
           ++ pulse 63 24 (fan Needle 4.2 aim 5 0.12)
    pressure = case bossPhase f of
      Undertow -> []
      Whirlpool -> pulse 87 24 (fan Needle (3+boost) aim 2 0.17)
      Eclipse -> pulse 58 17 (fan Needle (3.3+boost) aim 3 0.14)
                 ++ pulse 104 52 (ring Ember 2.1 15 twist)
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
    n = stage g
    cast = special i && energy g >= 100 && not (caution t)
    burst = cast && not (focus i)
    beam = if cast && focus i then 72 else max 0 (lance g-1)
    (x,y) = pilot g
    motion = if focus i then 1 else 3 + speed g
    p = (clamp 20 696 (x + horizontal i*motion), clamp 58 346 (y + vertical i*motion))
    shoot = firing i && reload g == 0
    angles = case spread g of { 0 -> [0]; 1 -> [-1,0]; _ -> [-1,0,1] }
    formation = g { pilot = p, focused = focus i, trail = take 21 (p:trail g) }
    fired = [Shot (add p (19,0)) (9,dy) | shoot, dy <- angles]
         ++ [Shot (add q (8,0)) (9,0) | shoot, q <- escorts formation]
    incoming = if caution t then [] else filter ((> -50) . fst . pos) (map moveFoe (foes g) ++ wave n t)
    blast f | burst = 12 + reactor g*5
            | beam > 0 && mod beam 4 == 0 && fst (pos f) >= fst p
                && abs (snd (pos f)-snd p) <= radius (kind f)+8 = 3+reactor g
            | otherwise = 0
    struck = [f { hp = hp f - blast f } | f <- incoming]
    (afterShots,bullets,shotKills) = foldl' resolve (filter ((>0) . hp) struck,[],filter ((<=0) . hp) struck)
                                        (moveShots (fired ++ shots g))
    launch = firing i && seeker g && missileWait g == 0
    torpedoes = map (advanceMissile afterShots) ([Shot (add p (0,10)) (7,1) | launch] ++ missiles g)
    onScreen (Shot (u,v) _) = u < 740 && v >= 38 && v <= 368
    (alive,rockets,dead) = foldl' resolve (afterShots,[],shotKills) (filter onScreen torpedoes)
    fruitAttacks = [c | f <- alive, Just c <- [cherry f]]
    hostile = if caution t || burst then [] else movePellets (hazards g) ++ concatMap (volley n t p) alive
              ++ concat [blossom (fruit c) | c <- fruitAttacks, fuse c == 0]
    driftCapsule q@(cx,cy)
      | focus i && near 84 p q = (cx+4*signum (fst p-cx),cy+4*signum (snd p-cy))
      | otherwise = (cx-2,cy)
    drops = [driftCapsule q | q <- capsules g, fst q > -15] ++ map pos (filter prize dead)
    collected = length (filter (near 24 p) drops)
    crates = [(item,driftCapsule q) | (item,q) <- cargo g, fst q > -15]
          ++ [(item,(728,110 + mod (n*33+t) 185))
             | (at,item) <- [(650,Repair),(1490,if even n then PearlCharm else Reactor)], t == at]
    salvaged = [item | (item,q) <- crates, near 24 p q]
    stock = min 3 (charms g + length (filter (==PearlCharm) salvaged))
    hurt = not burst && grace g == 0 && (any (near (coreRadius+pelletRadius) p . pelletAt) hostile
           || any (near (7+coreRadius) p . fruit) fruitAttacks
           || any (\f -> near (radius (kind f)+coreRadius) p (pos f) || inScoop p f
                        || maybe False (inRay p) (caramel f) || any (inChain p) (broadsides f)) alive)
    life = min 6 (lives g + length (filter (==Repair) salvaged)) - fromEnum (hurt && not (shield g))
    revived = life == 0 && stock > 0
    won = any isBoss dead
    points f = case kind f of { Squid -> 100; Puffer -> 250; Crab -> 400; _ -> 5000*n }
    result = formation
      { phase = if won then (if n == finalStage then Clear else Port) else if life == 0 && not revived then Lost else Playing
      , tick = t, pilot = p, lives = if revived then 3 else life
      , grace = if revived then 180 else if hurt then 110 else if burst then max 48 (grace g) else max 0 (grace g-1)
      , charms = stock - fromEnum revived, reactor = min 5 (reactor g + length (filter (==Reactor) salvaged))
      , cargo = [(item,q) | (item,q) <- crates, not (near 24 p q)]
      , energy = if cast then 0 else min 100 (energy g + length dead*4 + collected*8 + fromEnum (mod t 6 == 0))
      , surge = if burst || revived then 35 else max 0 (surge g-1), lance = beam
      , shield = shield g && not hurt
      , gauge = if collected == 0 then gauge g else 1 + mod (gauge g+collected-1) 5
      , score = score g + 50*collected + sum (map points dead)
      , reload = if shoot then 8 else max 0 (reload g-1)
      , foes = alive, shots = bullets, hazards = if revived then [] else hostile, missiles = rockets
      , missileWait = if launch then 29 else max 0 (missileWait g-1)
      , capsules = filter (not . near 24 p) drops
      , sparks = [(q,ttl-1) | (q,ttl) <- sparks g, ttl > 1] ++ [(pos f,14) | f <- dead]
      , effects = [Gun | shoot] ++ [Rocket | launch] ++ [Detonate | not won && not (null dead)]
               ++ [Damage | hurt] ++ [Collect | collected > 0 || not (null salvaged)] ++ [Install | gauge before /= gauge g]
               ++ [Cannon | cast || any specialBeat alive] ++ [Install | revived] ++ [Rupture | won]
      }
    specialBeat f = kind f == Pudding && (age f `elem` [90,178] || case dessert (age f) of
      Spoon -> mod (age f) 300 == 220
      Blossom -> mod (age f) 300 == 206
      Brulee -> mod (age f) 300 == 175)
