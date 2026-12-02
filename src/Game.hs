{-# LANGUAGE Strict #-}
module Game (module Game, module Pellet) where

import Data.Bits (bit, testBit, (.|.))
import Data.List (foldl')
import Campaign
import Pellet

data Phase = Title | Playing | Paused | Port | Lost | Clear deriving (Eq, Show)
data Supply = Repair | PearlCharm | Reactor deriving (Eq, Show)
data Input = Input { horizontal, vertical :: Int, firing, upgrade, confirm, pause, focus, special :: Bool,
                     supply :: Maybe Supply }
  deriving (Eq, Show)
idle :: Input
idle = Input 0 0 False False False False False False Nothing

data Kind = Squid | Puffer | Crab | Pudding | Admiral Int deriving (Eq, Show)
data Foe = Foe { kind :: Kind, pos :: Point, lane, age, hp :: Int, prize :: Bool }
  deriving (Eq, Show)
data Shot = Shot Point Point deriving (Eq, Show)
data Spark = Spark Point Int deriving (Eq, Show)
data Crate = Crate Supply Point deriving (Eq, Show)
data Path = End | Step Point Path deriving (Eq, Show)

data Cue = Gun | Rocket | Detonate | Damage | Collect | Install | Cannon | Rupture
  deriving (Eq, Enum, Bounded, Show)

pelletRadius, coreRadius :: Int
pelletRadius = 3
coreRadius = 3

data Game = Game
  { phase :: Phase, tick :: Int, pilot :: Point, lives, grace, score :: Int
  , gauge, speed, spread :: Int, shield :: Bool, reload :: Int
  , foes :: [Foe], shots :: [Shot], hazards :: Pellets, capsules :: [Point]
  , focused :: Bool, options :: Int, seeker :: Bool, missileWait :: Int
  , trail :: Path, missiles :: [Shot]
  , sparks :: [Spark]
  , cueBits :: Int
  , stage, charms, reactor, energy, surge, lance :: Int
  , cargo :: [Crate]
  } deriving (Eq, Show)

effects :: Game -> [Cue]
effects g = [c | c <- [Gun .. Rupture], testBit (cueBits g) (fromEnum c)]

initial :: Game
initial = Game
  { phase = Title, tick = 0, pilot = P 100 204, lives = 3, grace = 0, score = 0
  , gauge = 0, speed = 0, spread = 0, shield = False, reload = 0
  , foes = [], shots = [], hazards = emptyPellets, capsules = [], focused = False
  , options = 0, seeker = False, missileWait = 0, trail = End, missiles = [], sparks = [], cueBits = 0
  , stage = 1, charms = 1, reactor = 1, energy = 100, surge = 0, lance = 0, cargo = [] }

started :: Game
started = initial { phase = Playing }

-- One deterministic 1/60-second transition. Action buttons are rising edges.
step :: Input -> Game -> Game
step i g = case phase g of
  Title | confirm i -> started
  Lost  | confirm i -> started
  Clear | confirm i -> started
  Port | Just item <- supply i -> resupply item g
       | confirm i -> resupply Repair g
  Paused | pause i -> g { phase = Playing }
  Playing | pause i -> g { phase = Paused }
          | otherwise -> advance i g
  _ -> g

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
clamp lo hi v | v < lo = lo | v > hi = hi | otherwise = v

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

pushPath :: Int -> Point -> Path -> Path
pushPath maxLen p path = Step p (trim (maxLen - 1) path)
  where
    trim 0 _ = End
    trim _ End = End
    trim k (Step q rest) = Step q (trim (k - 1) rest)

pathAt :: Int -> Point -> Path -> Point
pathAt 0 _ (Step q _) = q
pathAt _ def End = def
pathAt k def (Step _ rest) = pathAt (k - 1) def rest

-- The escorts fan out during normal flight and tuck in for focused fire.
escorts :: Game -> [Point]
escorts g = case options g of
  0 -> []
  1 -> [add (pathAt 10 def tr) (P (-12) (-dy))]
  _ -> [add (pathAt 10 def tr) (P (-12) (-dy)), add (pathAt 20 def tr) (P (-12) dy)]
  where dy = if focused g then 12 else 25; def = pilot g; tr = trail g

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
  | kind f /= Pudding = Nothing
  | dessert (age f) /= Spoon || frame < 160 = Nothing
  | frame < 220 = Just (Mark height)
  | otherwise = Just (Sweep (P (720 - 22 * min (frame-220) (299-frame)) height))
  where
    frame = mod (age f) 300
    ~height = bossHeight (lane f) (age f - frame + 160)

data Cherry = Cherry { fruit :: Point, landing :: Point, fuse :: Int } deriving (Eq, Show)

cherry :: Foe -> Maybe Cherry
cherry f
  | kind f /= Pudding = Nothing
  | dessert a /= Blossom || elapsed < 0 || elapsed > 96 = Nothing
  | otherwise =
      let u = min 64 elapsed
          sx = px (pos f)
          sy = bossHeight (lane f) (a-elapsed) - 50
          tx = 220 + mod (a `div` 300 * 71) 160
          ty = 141 + mod (a `div` 300 * 47) 110
          x = sx + (tx-sx)*u `div` 64
          y = sy + (ty-sy)*u `div` 64 - u*(64-u) `div` 18
      in Just (Cherry (P x y) (P tx ty) (96-elapsed))
  where
    a = age f
    elapsed = mod a 300 - 110

emitBlossom :: Point -> Volley
emitBlossom p = go (0 :: Int)
  where
    go 8 = mempty
    go n = let petal = fromIntegral n * (pi / 4)
           in pushPellet (emit Needle p 2.9 petal)
           <> pushPellet (emit Ember p 2.15 (petal - 0.11))
           <> pushPellet (emit Ember p 2.15 (petal + 0.11))
           <> go (n + 1)

blossom :: Point -> [Pellet]
blossom p = pelletsToList (runVolley (emitBlossom p))

data Ray = Ray { nozzle :: Point, raySlope :: Int, burning :: Bool } deriving (Eq, Show)

caramel :: Foe -> Maybe Ray
caramel f
  | kind f /= Pudding = Nothing
  | dessert a /= Brulee || frame < 110 || frame >= 210 = Nothing
  | otherwise = Just (Ray (add (pos f) (P (-43) 10)) slope (frame >= 175))
  where
    a = age f
    frame = mod a 300
    slope = if py (pos f) > 202 then 1 else -1

rayHeight :: Ray -> Int -> Int
rayHeight r x = let P u v = nozzle r in v + (x-u)*raySlope r `div` 4

inRay :: Point -> Ray -> Bool
inRay (P x y) r = burning r && x <= px (nozzle r) && abs (y-rayHeight r x) <= 7+coreRadius

inScoop :: Point -> Foe -> Bool
inScoop p@(P x y) f = case scoop f of
  Just (Sweep (P tip h)) -> near 16 p (P (tip+16) h) || (x >= tip+16 && abs (y-h) <= 7)
  _ -> False

-- Each anchor chain unfolds from the bow, leaving a 58-pixel passage.
-- Both the warning and the moving chain use the same row coordinates.
data Broadside = Rangefinder Int | AnchorChain [Point] deriving (Eq, Show)

broadsides :: Foe -> [Broadside]
broadsides f
  | kind f /= Pudding = []
  | otherwise = salvo 90 146 ++ salvo 178 258
  where
    salvo start gap
      | elapsed >= -48 && elapsed < 0 = [Rangefinder gap]
      | elapsed < 0 || elapsed > 146 = []
      | otherwise = [AnchorChain [P x (origin+(row-origin)*opening `div` 28)
                                 | row <- [48,60..360], abs (row-gap) > 29]]
      where
        elapsed = age f-start
        opening = min 28 elapsed
        x = 545-elapsed*4
        ~origin = bossHeight (lane f) start + 16

inChain :: Point -> Broadside -> Bool
inChain _ (Rangefinder _) = False
inChain p (AnchorChain links) = any (near (5+coreRadius) p) links

hitBroadsides :: Point -> Foe -> Bool
hitBroadsides p f
  | kind f /= Pudding = False
  | otherwise = hitSalvo 90 146 || hitSalvo 178 258
  where
    hitSalvo start gap =
      let elapsed = age f - start
          x = 545 - elapsed * 4
      in elapsed >= 0 && elapsed <= 146 && abs (px p - x) <= 5 + coreRadius &&
         let opening = min 28 elapsed
             origin = bossHeight (lane f) start + 16
             checkRow row
               | row > 360 = False
               | abs (row - gap) > 29 && near (5 + coreRadius) p (P x (origin + (row - origin) * opening `div` 28)) = True
               | otherwise = checkRow (row + 12)
         in checkRow 48

advanceMissile :: [Foe] -> Shot -> Shot
advanceMissile fs (Shot q@(P x y) (P _ vy)) = Shot (add q v) v
  where
    findTarget [] bd by' = (bd, by')
    findTarget (f : rest) bd by' =
      let P u h = pos f; d = u - x + abs (h - y)
      in if u >= x && (d < bd || (d == bd && h < by'))
           then findTarget rest d h else findTarget rest bd by'
    (bestDist, targetY) = findTarget fs maxBound 0
    dy = if bestDist == maxBound then vy - signum vy else clamp (-4) 4 (vy + signum (targetY - y))
    v = P 7 dy

wave :: Int -> Int -> [Foe]
wave n t
  | t == bossTime = [Foe (if n == 1 then Pudding else Admiral n) (P 775 205) 205 0 (maxHull n) False]
  | t >= bossTime || caution t || t < 36 || slot >= count || offset /= 0 = []
  | otherwise =
      let formation = orderAt (route n) group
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
      in [Foe k (P 748 y) y (slot*7) health (slot == 2 || slot == 0)]
  where
    (group,within) = divMod (t-36) (174-4*(n-1))
    (slot,offset) = divMod within (23-(n-1) `div` 3)
    count = if n >= 6 then 5 else 4

moveFoe :: Foe -> Foe
moveFoe f = f { pos = nextPos, age = a }
  where
    a = age f + 1
    x = px (pos f)
    drift amp freq = lane f + round (amp * sin (fromIntegral a / freq :: Double))
    nextPos = case kind f of
      Squid -> P (x-3) (drift 41 23)
      Puffer -> P (x-2) (drift 50 39)
      Crab -> P (x - (if mod a 108 < 48 then 4 else 1)) (drift 62 43)
      Pudding -> P (max 610 (x-2)) (bossHeight (lane f) a)
      Admiral n -> P (max 590 (x-3)) (drift (62+fromIntegral n*2) (66-fromIntegral n*2))

emitVolley :: Int -> Int -> Point -> Foe -> Volley
emitVolley n t p@(P ux uy) f
  -- Let enemies enter and keep a small safe zone around their muzzle.
  | x > 706 || x < 18 || near 54 p muzzle = mempty
  | otherwise = case kind f of
      Squid | mod a (90-rank*2) == 34 -> fan Needle (2.8+boost) aim (if late then 2 else 1) 0.18
      Puffer | mod a (78-rank) == 43 -> ring Pearl (2.1+boost) (if late then 18+rank else 14+rank) (fromIntegral a*0.025)
             | late && mod a 78 == 66 -> fan Needle 3.3 aim 1 0.14
      Crab | let m = mod a 108, m == 52 || m == 64 || m == 76 ->
        pushPellet (emit Ember (add muzzle (P 0 (-12))) 3.3 (pi-0.13))
        <> pushPellet (emit Ember (add muzzle (P 0 12)) 3.3 (pi+0.13))
      Pudding | a > 75 -> bossPattern (bossPhase f)
      Admiral level | a > 75 -> signature level <> pressure
      _ -> mempty
  where
    late = t >= bossTime `div` 2
    rank = n-1
    boost = fromIntegral rank*0.07
    a = age f
    muzzle@(P x y) = add (pos f) (P (if isBoss f then -65 else -14) 0)
    ~aim = atan2 (fromIntegral (uy-y)) (fromIntegral (ux-x))
    fan :: Pattern -> Double -> Double -> Int -> Double -> Volley
    fan style v center sides gap = go (-sides)
      where go ray | ray > sides = mempty
                   | otherwise = pushPellet (emit style muzzle v (center + fromIntegral ray*gap)) <> go (ray+1)
    ring :: Pattern -> Double -> Int -> Double -> Volley
    ring style v count angle = go 0
      where stepAngle = 2*pi/fromIntegral count
            go ray | ray >= count = mempty
                   | otherwise = pushPellet (emit style muzzle v (angle + stepAngle*fromIntegral ray)) <> go (ray+1)
    {-# INLINE pulse #-}
    pulse period offset ~attack = if mod a period == offset then attack else mempty
    twist = 0.085 * fromIntegral a
    -- Each commander has a different recurring phrase. Damage adds a second voice.
    signature level = case level of
      2 -> pulse 68 0 (fan Needle 3.5 (aim-0.17) 2 0.09) <> pulse 68 16 (fan Needle 3.5 (aim+0.17) 2 0.09)
      3 -> pulse 9 0 (ring Pearl 2.3 4 twist)
      4 -> pulse 88 0 (fan Ember 3.8 aim 2 0.16) <> pulse 88 11 (fan Ember 3.8 aim 2 0.16) <> pulse 88 22 (fan Ember 3.8 aim 2 0.16)
      5 -> pulse 38 0 (ring Pearl 2.0 18 twist <> ring Needle 2.9 9 (-twist))
      6 -> pulse 42 0 (fan Ember 3.4 (pi+0.26*sin twist) 6 0.10)
      7 -> pulse 8 0 (fan Pearl 3.2 (pi+0.55*sin (fromIntegral a/21)) 2 0.10)
      8 -> pulse 62 0 (fan Pearl 4.4 aim 4 0.13) <> pulse 62 22 (ring Needle 2.0 18 twist)
      9 -> pulse 12 0 (ring Ember 2.8 7 twist) <> pulse 60 30 (fan Needle 4.1 aim 4 0.13)
      _ -> pulse 15 0 (ring Pearl 2.6 8 twist <> ring Ember 2.0 6 (-twist))
           <> pulse 63 24 (fan Needle 4.2 aim 5 0.12)
    pressure = case bossPhase f of
      Undertow -> mempty
      Whirlpool -> pulse 87 24 (fan Needle (3+boost) aim 2 0.17)
      Eclipse -> pulse 58 17 (fan Needle (3.3+boost) aim 3 0.14)
                 <> pulse 104 52 (ring Ember 2.1 15 twist)
    bossPattern Undertow =
      pulse 46 0 (fan Needle 3.3 aim 4 0.12)
      <> pulse 72 20 (ring Pearl 2.0 24 twist)
    bossPattern Whirlpool =
      pulse 9 0 (ring Pearl 2.45 5 twist)
      <> pulse 83 38 (fan Needle 3.5 aim 3 0.11)
    bossPattern Eclipse =
      pulse 22 0 (ring Ember 2.55 13 twist)
      <> pulse 22 11 (ring Pearl 2.05 13 (-twist))
      <> pulse 92 32 (fan Needle 3.6 aim 2 0.14)

volley :: Int -> Int -> Point -> Foe -> [Pellet]
volley n t p f = pelletsToList (runVolley (emitVolley n t p f))

data Battle = Battle [Foe] [Shot] [Foe]

resolve :: Battle -> Shot -> Battle
resolve (Battle fs0 live dead) s@(Shot p _)
  | any (\f -> near (radius (kind f)) p (pos f)) fs0 = strike fs0
  | otherwise = Battle fs0 (s:live) dead
  where
    strike [] = Battle fs0 (s:live) dead
    strike (f:rest)
      | near (radius (kind f)) p (pos f) =
          if hp f <= 1 then Battle rest live (f:dead) else Battle (f { hp = hp f-1 }:rest) live dead
      | otherwise = let Battle rest' live' dead' = strike rest in Battle (f:rest') live' dead'

stepShot :: Battle -> Shot -> Battle
stepShot b (Shot q v) =
  let p@(P x y) = add q v
  in if x >= -10 && x <= 750 && y >= 38 && y <= 372 then resolve b (Shot p v) else b

advance :: Input -> Game -> Game
advance i before = result
  where
    g = if upgrade i then equip before else before
    t = tick g + 1
    n = stage g
    cast = special i && energy g >= 100 && not (caution t)
    burst = cast && not (focus i)
    beam = if cast && focus i then 72 else max 0 (lance g-1)
    P x y = pilot g
    motion = if focus i then 1 else 3 + speed g
    p = P (clamp 20 696 (x + horizontal i*motion)) (clamp 58 346 (y + vertical i*motion))
    shoot = firing i && reload g == 0
    formation = g { pilot = p, focused = focus i, trail = pushPath 21 p (trail g) }
    fired | not shoot = []
          | otherwise =
              let pMain = add p (P 19 0)
                  main = case spread g of
                    0 -> [Shot pMain (P 9 0)]
                    1 -> [Shot pMain (P 9 (-1)), Shot pMain (P 9 0)]
                    _ -> [Shot pMain (P 9 (-1)), Shot pMain (P 9 0), Shot pMain (P 9 1)]
              in main ++ [Shot (add q (P 8 0)) (P 9 0) | q <- escorts formation]
    incoming = if caution t then []
               else foldr (\f acc -> let f' = moveFoe f in if px (pos f') > -50 then f':acc else acc) (wave n t) (foes g)
    hasBlast = burst || (beam > 0 && mod beam 4 == 0)
    blast f | burst = 12 + reactor g*5
            | beam > 0 && mod beam 4 == 0 && px (pos f) >= px p
                && abs (py (pos f)-py p) <= radius (kind f)+8 = 3+reactor g
            | otherwise = 0
    Battle alive0 _ kills0
      | not hasBlast = Battle incoming [] []
      | otherwise = foldr (\f (Battle al sp kl) ->
          let dmg = blast f; hp' = hp f - dmg
          in if hp' > 0 then Battle (if dmg == 0 then f:al else f { hp = hp' }:al) sp kl
             else Battle al sp (f { hp = hp' }:kl)) (Battle [] [] []) incoming
    Battle afterShots bullets shotKills = foldl' stepShot (foldl' stepShot (Battle alive0 [] kills0) fired) (shots g)
    launch = firing i && seeker g && missileWait g == 0
    stepMis targetFoes b m =
      let s@(Shot (P u v) _) = advanceMissile targetFoes m
      in if u < 740 && v >= 38 && v <= 368 then resolve b s else b
    bWithLaunch = if launch then stepMis afterShots (Battle afterShots [] shotKills) (Shot (add p (P 0 10)) (P 7 1))
                  else Battle afterShots [] shotKills
    Battle alive rockets dead = foldl' (stepMis afterShots) bWithLaunch (missiles g)
    fruitAttacks = [c | f <- alive, Just c <- [cherry f]]
    newVolleys = foldMap (emitVolley n t p) alive
              <> foldMap (\c -> if fuse c == 0 then emitBlossom (fruit c) else mempty) fruitAttacks
    hostile = if caution t || burst then emptyPellets else stepPellets (hazards g) newVolleys
    driftCapsule q@(P cx cy)
      | focus i && near 84 p q = P (cx+4*signum (px p-cx)) (cy+4*signum (py p-cy))
      | otherwise = P (cx-2) cy
    drops = [driftCapsule q | q <- capsules g, px q > -15] ++ [pos f | f <- dead, prize f]
    collected = length (filter (near 24 p) drops)
    spawnCrate | t == 650 = [Crate Repair (P 728 (110 + mod (n*33+t) 185))]
               | t == 1490 = [Crate (if even n then PearlCharm else Reactor) (P 728 (110 + mod (n*33+t) 185))]
               | otherwise = []
    crates = [Crate item (driftCapsule q) | Crate item q <- cargo g, px q > -15] ++ spawnCrate
    salvaged = [item | Crate item q <- crates, near 24 p q]
    stock = min 3 (charms g + length (filter (==PearlCharm) salvaged))
    hurt = not burst && grace g == 0 && (anyPelletNear (coreRadius+pelletRadius) p hostile
           || any (near (7+coreRadius) p . fruit) fruitAttacks
           || any (\f -> near (radius (kind f)+coreRadius) p (pos f) || inScoop p f
                        || maybe False (inRay p) (caramel f) || hitBroadsides p f) alive)
    life = min 6 (lives g + length (filter (==Repair) salvaged)) - fromEnum (hurt && not (shield g))
    revived = life == 0 && stock > 0
    won = any isBoss dead
    points f = case kind f of { Squid -> 100; Puffer -> 250; Crab -> 400; _ -> 5000*n }
    flag cond cue = if cond then bit (fromEnum cue) else 0
    cues = flag shoot Gun .|. flag launch Rocket .|. flag (not won && not (null dead)) Detonate
       .|. flag hurt Damage .|. flag (collected > 0 || not (null salvaged)) Collect
       .|. flag (gauge before /= gauge g || revived) Install
       .|. flag (cast || any specialBeat alive) Cannon .|. flag won Rupture
    result = formation
      { phase = if won then (if n == finalStage then Clear else Port) else if life == 0 && not revived then Lost else Playing
      , tick = t, pilot = p, lives = if revived then 3 else life
      , grace = if revived then 180 else if hurt then 110 else if burst then max 48 (grace g) else max 0 (grace g-1)
      , charms = stock - fromEnum revived, reactor = min 5 (reactor g + length (filter (==Reactor) salvaged))
      , cargo = [c | c@(Crate _ q) <- crates, not (near 24 p q)]
      , energy = if cast then 0 else min 100 (energy g + length dead*4 + collected*8 + fromEnum (mod t 6 == 0))
      , surge = if burst || revived then 35 else max 0 (surge g-1), lance = beam
      , shield = shield g && not hurt
      , gauge = if collected == 0 then gauge g else 1 + mod (gauge g+collected-1) 5
      , score = score g + 50*collected + foldl' (\acc f -> acc + points f) 0 dead
      , reload = if shoot then 8 else max 0 (reload g-1)
      , foes = alive, shots = bullets, hazards = if revived then emptyPellets else hostile, missiles = rockets
      , missileWait = if launch then 29 else max 0 (missileWait g-1)
      , capsules = filter (not . near 24 p) drops
      , sparks = [Spark q (ttl-1) | Spark q ttl <- sparks g, ttl > 1] ++ [Spark (pos f) 14 | f <- dead]
      , cueBits = cues
      }
    specialBeat f = kind f == Pudding && (age f == 90 || age f == 178 || case dessert (age f) of
      Spoon -> mod (age f) 300 == 220
      Blossom -> mod (age f) 300 == 206
      Brulee -> mod (age f) 300 == 175)
