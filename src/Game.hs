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

data Kind = Squid | Puffer | Crab | Vanguard Int | Pudding | Admiral Int deriving (Eq, Show)
data Foe = Foe { kind :: Kind, pos :: Point, lane, age, hp :: Int, prize :: Bool, flash :: Int }
  deriving (Eq, Show)

mkFoe :: Kind -> Point -> Int -> Int -> Int -> Bool -> Foe
mkFoe k p l a h pr = Foe k p l a h pr 0

data Shot = Shot Point Point deriving (Eq, Show)
-- Spark kind: 0 = explosion, 1 = bullet impact, 2 = graze lightning
data Spark = Spark Point Int Int deriving (Eq, Show)
data Crate = Crate Supply Point deriving (Eq, Show)
data Path = End | Step Point Path deriving (Eq, Show)

data Cue = Gun | Rocket | Detonate | Damage | Collect | Install | Cannon | Rupture | Hit | Graze | Cancel
  deriving (Eq, Enum, Bounded, Show)

pelletRadius, coreRadius :: Int
pelletRadius = 3
coreRadius = 3

data Game = Game
  { phase :: Phase, tick :: Int, pilot :: Point, lives, grace, score :: Int
  , gauge, speed, spread, shield, reload :: Int
  , foes :: [Foe], shots :: [Shot], hazards :: Pellets, capsules :: [Point]
  , focused :: Bool, options, seeker, missileWait :: Int
  , trail :: Path, missiles :: [Shot]
  , sparks :: [Spark], stars :: [Point]
  , cueBits :: Int
  , stage, charms, reactor, energy, surge, lance :: Int
  , overdrive, chain, chainTimer, shake :: Int
  , cargo :: [Crate]
  } deriving (Eq, Show)

effects :: Game -> [Cue]
effects g = [c | c <- [Gun .. Cancel], testBit (cueBits g) (fromEnum c)]

multiplier :: Game -> Int
multiplier g = min 8 (1 + chain g `div` 8)

initial :: Game
initial = Game
  { phase = Title, tick = 0, pilot = P 100 204, lives = 3, grace = 0, score = 0
  , gauge = 0, speed = 0, spread = 0, shield = 0, reload = 0
  , foes = [], shots = [], hazards = emptyPellets, capsules = [], focused = False
  , options = 0, seeker = 0, missileWait = 0, trail = End, missiles = []
  , sparks = [], stars = [], cueBits = 0
  , stage = 1, charms = 1, reactor = 1, energy = 100, surge = 0, lance = 0
  , overdrive = 0, chain = 0, chainTimer = 0, shake = 0, cargo = [] }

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
  { phase = Playing, stage = stage g + 1, score = score g
  , lives = min 6 (lives g + if item == Repair then 3 else 1)
  , charms = min 3 (charms g + fromEnum (item == PearlCharm))
  , reactor = min 5 (reactor g + fromEnum (item == Reactor))
  , speed = speed g, spread = spread g, options = options g, shield = shield g, seeker = seeker g
  , gauge = gauge g, grace = 90 }

isBoss, isElite :: Foe -> Bool
isBoss f = case kind f of { Pudding -> True; Admiral _ -> True; _ -> False }
isElite f = case kind f of { Vanguard _ -> True; _ -> False }

bossHealth :: Int
bossHealth = 840

maxHull :: Int -> Int
maxHull n = bossHealth + (n-1)*210

vanguardHull :: Int -> Int
vanguardHull n = 190 + n*45

hull :: Foe -> Int
hull f = case kind f of
  Admiral n -> maxHull n
  Vanguard n -> vanguardHull n
  _ -> bossHealth

clamp :: Int -> Int -> Int -> Int
clamp lo hi v | v < lo = lo | v > hi = hi | otherwise = v

radius :: Kind -> Int
radius Squid = 17
radius Puffer = 20
radius Crab = 21
radius (Vanguard _) = 34
radius Pudding = 55
radius (Admiral _) = 52

slotMaxed :: Game -> Int -> Bool
slotMaxed g slot = case slot of
  1 -> speed g >= 4
  2 -> spread g >= 4
  3 -> shield g >= 3
  4 -> options g >= 4
  5 -> seeker g >= 3
  _ -> False

equip :: Game -> Game
equip g = case gauge g of
  1 | speed g < 4   -> g { gauge = 0, speed = speed g + 1 }
    | otherwise     -> boost
  2 | spread g < 4  -> g { gauge = 0, spread = spread g + 1 }
    | otherwise     -> boost
  3 | shield g < 3  -> g { gauge = 0, shield = shield g + 1 }
    | otherwise     -> boost
  4 | options g < 4 -> g { gauge = 0, options = options g + 1 }
    | otherwise     -> boost
  5 | seeker g < 3  -> g { gauge = 0, seeker = seeker g + 1 }
    | otherwise     -> boost
  _ -> g
  where
    boost = g
      { gauge = 0
      , overdrive = max 360 (overdrive g + 240)
      , energy = min 100 (energy g + 40)
      , score = score g + 1000 * multiplier g }

bossTime, vanguardTime :: Int
bossTime = 2340
vanguardTime = 1080

caution :: Int -> Bool
caution t = t >= bossTime-150 && t < bossTime

takeStrict :: Int -> [a] -> [a]
takeStrict n xs | n <= 0 = [] | otherwise = case xs of { [] -> []; y:ys -> y : takeStrict (n-1) ys }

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

-- Up to 4 escorts trail behind during wide flight and lock into a tight spearhead in Focus.
escorts :: Game -> [Point]
escorts g
  | cnt <= 0 = []
  | focused g = take cnt
      [ add p (P 6 (-11)), add p (P 6 11), add p (P (-6) (-20)), add p (P (-6) 20) ]
  | otherwise = take cnt
      [ add (pathAt 9 p tr)  (P (-12) (-24))
      , add (pathAt 17 p tr) (P (-12) 24)
      , add (pathAt 25 p tr) (P (-22) (-42))
      , add (pathAt 33 p tr) (P (-22) 42) ]
  where cnt = options g; p = pilot g; tr = trail g

data BossPhase = Undertow | Whirlpool | Eclipse deriving (Eq, Show)

bossPhase :: Foe -> BossPhase
bossPhase f
  | hp f > 2 * hull f `div` 3 = Undertow
  | hp f > hull f `div` 3 = Whirlpool
  | otherwise = Eclipse

data Scoop = Mark Int | Sweep Point deriving (Eq, Show)

-- Each phrase pairs health-based danmaku with a telegraphed signature heavy attack.
data Dessert = Spoon | Blossom | Brulee deriving (Eq, Show)

dessert :: Int -> Dessert
dessert a = case (a `div` 300) `mod` 3 of
  0 -> Spoon
  1 -> Blossom
  _ -> Brulee

phrasePeriod :: Kind -> Int
phrasePeriod Pudding = 300
phrasePeriod (Admiral 10) = 240
phrasePeriod (Admiral _) = 270
phrasePeriod _ = 300

heavyAttack :: Kind -> Int -> Maybe Dessert
heavyAttack Pudding a = Just (dessert a)
heavyAttack (Admiral n) a
  | a < 90 = Nothing
  | n == 10 = Just $ case (a `div` 240) `mod` 3 of { 0 -> Spoon; 1 -> Blossom; _ -> Brulee }
  | n == 2 || n == 4 || n == 9 = Just $ if even (a `div` 270) then Spoon else Blossom
  | n == 3 || n == 6 || n == 8 = Just $ if even (a `div` 270) then Brulee else Spoon
  | otherwise = Just $ if even (a `div` 270) then Blossom else Brulee
heavyAttack _ _ = Nothing

bob :: Int -> Int
bob a = round (93 * sin (fromIntegral a / 63 :: Double))

flagshipBob :: Kind -> Int -> Int
flagshipBob Pudding a = bob a
flagshipBob (Admiral n) a = round ((62 + fromIntegral n * 2) * sin (fromIntegral a / (66 - fromIntegral n * 2) :: Double))
flagshipBob _ _ = 0

flagshipHeight :: Kind -> Int -> Int -> Int
flagshipHeight k center a
  | heavyAttack k a == Just Brulee && frame >= 110 && frame < pLen - 60 =
      let locked = flagshipBob k (a - frame + 110)
          release = clamp 0 30 (frame - (pLen - 90))
      in center + ((30 - release) * locked + release * flagshipBob k a) `div` 30
  | otherwise = center + flagshipBob k a
  where pLen = phrasePeriod k; frame = mod a pLen

bossHeight :: Int -> Int -> Int
bossHeight = flagshipHeight Pudding

-- Lock the lane height at the start of the wind-up, then sweep from right to left.
scoop :: Foe -> Maybe Scoop
scoop f
  | not (isBoss f) = Nothing
  | heavyAttack k a /= Just Spoon || frame < startF = Nothing
  | frame < sweepF = Just (Mark height)
  | otherwise = Just (Sweep (P (720 - 22 * min (frame - sweepF) (pLen - 1 - frame)) height))
  where
    k = kind f; a = age f; pLen = phrasePeriod k; frame = mod a pLen
    startF = pLen - 140; sweepF = pLen - 80
    ~height = flagshipHeight k (lane f) (a - frame + startF)

data Cherry = Cherry { fruit :: Point, landing :: Point, fuse :: Int } deriving (Eq, Show)

cherry :: Foe -> Maybe Cherry
cherry f
  | not (isBoss f) = Nothing
  | heavyAttack k a /= Just Blossom || elapsed < 0 || elapsed > 96 = Nothing
  | otherwise =
      let u = min 64 elapsed
          sx = px (pos f)
          sy = flagshipHeight k (lane f) (a - elapsed) - 50
          cyc = a `div` pLen
          tx = 200 + mod (cyc * 71) 210
          ty = 115 + mod (cyc * 47) 165
          x = sx + (tx-sx)*u `div` 64
          y = sy + (ty-sy)*u `div` 64 - u*(64-u) `div` 18
      in Just (Cherry (P x y) (P tx ty) (96 - elapsed))
  where
    k = kind f; a = age f; pLen = phrasePeriod k
    elapsed = mod a pLen - (pLen - 190)

emitBlossom :: Point -> Volley
emitBlossom p = go (0 :: Int)
  where
    go 8 = mempty
    go n = let petal = fromIntegral n * (pi / 4)
           in pushPellet (emit Needle p 3.0 petal)
           <> pushPellet (emit Ember p 2.25 (petal - 0.11))
           <> pushPellet (emit Ember p 2.25 (petal + 0.11))
           <> go (n + 1)

blossom :: Point -> [Pellet]
blossom p = pelletsToList (runVolley (emitBlossom p))

data Ray = Ray { nozzle :: Point, raySlope :: Int, burning :: Bool } deriving (Eq, Show)

caramel :: Foe -> Maybe Ray
caramel f
  | not (isBoss f) = Nothing
  | heavyAttack k a /= Just Brulee || frame < 110 || frame >= pLen - 90 = Nothing
  | otherwise = Just (Ray (add (pos f) (P (-43) 10)) slope (frame >= pLen - 125))
  where
    k = kind f; a = age f; pLen = phrasePeriod k; frame = mod a pLen
    slope = if py (pos f) > 202 then 1 else -1

rayHeight :: Ray -> Int -> Int
rayHeight r x = let P u v = nozzle r in v + (x-u)*raySlope r `div` 4

inRay :: Point -> Ray -> Bool
inRay (P x y) r = burning r && x <= px (nozzle r) && abs (y-rayHeight r x) <= 7+coreRadius

inScoop :: Point -> Foe -> Bool
inScoop p@(P x y) f = case scoop f of
  Just (Sweep (P tip h)) -> near 16 p (P (tip+16) h) || (x >= tip+16 && abs (y-h) <= 7)
  _ -> False

-- Anchor/curtain chains unfold from the flagship bow, leaving a 58-pixel passage.
data Broadside = Rangefinder Int | AnchorChain [Point] deriving (Eq, Show)

broadsideSpecs :: Foe -> [(Int, Int)]
broadsideSpecs f = case kind f of
  Pudding -> base ++ eclipseWall 360 198
    where base = [(90, 146), (178, 258)]
  Admiral n -> [(84, 136 + mod (n * 41) 128)] ++ eclipseWall 340 (132 + mod (n * 59 + age f `div` 340 * 83) 136)
  _ -> []
  where
    eclipseWall period gap
      | bossPhase f == Eclipse && age f >= 320 =
          let cycStart = (age f `div` period) * period + 40
          in [(cycStart, gap)]
      | otherwise = []

broadsides :: Foe -> [Broadside]
broadsides f
  | not (isBoss f) = []
  | otherwise = concatMap salvo (broadsideSpecs f)
  where
    salvo (start, gap)
      | elapsed >= -48 && elapsed < 0 = [Rangefinder gap]
      | elapsed < 0 || elapsed > 146 = []
      | otherwise = [AnchorChain [P x (origin+(row-origin)*opening `div` 28)
                                 | row <- [48,60..360], abs (row-gap) > 29]]
      where
        elapsed = age f - start
        opening = min 28 elapsed
        x = 545 - elapsed * 4
        ~origin = flagshipHeight (kind f) (lane f) start + 16

inChain :: Point -> Broadside -> Bool
inChain _ (Rangefinder _) = False
inChain p (AnchorChain links) = any (near (5+coreRadius) p) links

hitBroadsides :: Point -> Foe -> Bool
hitBroadsides p f
  | not (isBoss f) = False
  | otherwise = any hitSalvo (broadsideSpecs f)
  where
    hitSalvo (start, gap) =
      let elapsed = age f - start
          x = 545 - elapsed * 4
      in elapsed >= 0 && elapsed <= 146 && abs (px p - x) <= 5 + coreRadius &&
         let opening = min 28 elapsed
             origin = flagshipHeight (kind f) (lane f) start + 16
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
      in if u >= x - 20 && (d < bd || (d == bd && h < by'))
           then findTarget rest d h else findTarget rest bd by'
    (bestDist, targetY) = findTarget fs maxBound 0
    dy = if bestDist == maxBound then vy - signum vy else clamp (-6) 6 (vy + 2 * signum (targetY - y))
    v = P 10 dy

wave :: Int -> Int -> [Foe]
wave n t
  | t == bossTime = [mkFoe (if n == 1 then Pudding else Admiral n) (P 775 205) 205 0 (maxHull n) False]
  | t == vanguardTime = [mkFoe (Vanguard n) (P 760 202) 202 0 (vanguardHull n) True]
  | t >= bossTime || caution t || t < 30 || slot >= count || offset /= 0 = []
  | otherwise =
      let formation = orderAt (route n) group
          k | n > 1 && formation == Battery && even slot = Crab
            | n > 1 && formation == Convoy && (slot == 1 || slot == 4) = Puffer
            | mod group 4 == 2 && even slot = Crab
            | mod group 3 == 1 = Puffer
            | otherwise = Squid
          health = case k of
            Crab   -> 10 + n
            Puffer -> 5 + (n - 1) `div` 2
            _      -> 2 + (n - 1) `div` 3
          base = 92 + mod (group*73 + (n-1)*29) 186
          y | n == 1 && formation == Line = base
            | otherwise = case formation of
                Pincer -> if even slot then 104 else 296
                Dive -> 92 + mod (slot*37 + group*29) 186
                Battery -> if even slot then base else 396-base
                Convoy -> clamp 72 332 (base + (slot-2)*11)
                Line -> base
          hasPrize = slot == 0 || (n >= 5 && slot == 3)
      in [mkFoe k (P 748 y) y (slot*7) health hasPrize]
  where
    (group,within) = divMod (t-30) (136 - 3*(n-1))
    (slot,offset) = divMod within (18 - (n-1) `div` 3)
    count = if n >= 7 then 7 else if n >= 3 then 6 else 5

moveFoe :: Foe -> Foe
moveFoe f = f { pos = nextPos, age = a, flash = max 0 (flash f - 1) }
  where
    a = age f + 1
    x = px (pos f)
    drift amp freq = lane f + round (amp * sin (fromIntegral a / freq :: Double))
    nextPos = case kind f of
      Squid -> P (x-3) (drift 41 23)
      Puffer -> P (x-2) (drift 50 39)
      Crab -> P (x - (if mod a 108 < 48 then 4 else 1)) (drift 62 43)
      Vanguard _ ->
        let nx = if a < 90 then max 520 (x - 3) else if a < 540 then 520 + round (38 * sin (fromIntegral (a-90) / 34 :: Double)) else x - 4
        in P nx (drift 78 44)
      Pudding -> P (max 610 (x-2)) (flagshipHeight Pudding (lane f) a)
      Admiral n -> P (max 590 (x-3)) (flagshipHeight (Admiral n) (lane f) a)

emitVolley :: Int -> Int -> Point -> Foe -> Volley
emitVolley n t p@(P ux uy) f
  -- Let enemies enter and keep a small safe zone around their muzzle.
  | x > 706 || x < 18 || near 54 p muzzle = mempty
  | otherwise = case kind f of
      Squid | mod a (82-rank*2) == 30 -> fan Needle (2.9+boost) aim (if late then 2 else 1) 0.17
      Puffer | mod a (72-rank) == 38 -> ring Pearl (2.2+boost) (if late then 18+rank else 14+rank) (fromIntegral a*0.025)
             | late && mod a 72 == 58 -> fan Needle 3.4 aim 1 0.14
      Crab | let m = mod a 108, m == 52 || m == 64 || m == 76 ->
        pushPellet (emit Ember (add muzzle (P 0 (-12))) 3.5 (pi-0.13))
        <> pushPellet (emit Ember (add muzzle (P 0 12)) 3.5 (pi+0.13))
      Vanguard lv | a > 40 ->
        pulse 32 0 (fan Needle (3.3 + fromIntegral lv * 0.06) aim 2 0.14)
        <> pulse 48 24 (ring Pearl (2.2 + fromIntegral lv * 0.04) (10 + lv) twist)
      Pudding | a > 75 -> bossPattern (bossPhase f)
      Admiral level | a > 75 -> signature level <> pressure
      _ -> mempty
  where
    late = t >= bossTime `div` 2
    rank = n-1
    boost = fromIntegral rank*0.07
    a = age f
    muzzle@(P x y) = add (pos f) (P (if isBoss f then -65 else if isElite f then -30 else -14) 0)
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
    -- Each commander has a distinct recurring phrase; damage layers escalating crossfire.
    signature level = case level of
      2 -> pulse 42 0 (fan Needle 3.6 (aim-0.16) 3 0.09) <> pulse 42 14 (fan Needle 3.6 (aim+0.16) 3 0.09) <> pulse 42 28 (ring Pearl 2.2 14 twist)
      3 -> pulse 6 0 (ring Pearl 2.45 6 twist) <> pulse 48 24 (fan Ember 3.5 aim 2 0.14)
      4 -> pulse 60 0 (fan Ember 3.9 aim 3 0.14) <> pulse 60 10 (fan Ember 3.9 aim 4 0.11) <> pulse 60 20 (ring Pearl 2.3 16 (-twist))
      5 -> pulse 26 0 (ring Pearl 2.15 20 twist <> ring Needle 3.0 12 (-twist))
      6 -> pulse 24 0 (fan Ember 3.6 (pi+0.30*sin twist) 7 0.09) <> pulse 48 12 (ring Pearl 2.3 14 twist)
      7 -> pulse 6 0 (fan Pearl 3.4 (pi+0.58*sin (fromIntegral a/21)) 3 0.09)
      8 -> pulse 40 0 (fan Pearl 4.5 aim 5 0.11) <> pulse 40 18 (ring Needle 2.2 22 twist)
      9 -> pulse 9 0 (ring Ember 2.95 8 twist) <> pulse 42 21 (fan Needle 4.3 aim 5 0.11)
      _ -> pulse 10 0 (ring Pearl 2.75 10 twist <> ring Ember 2.15 8 (-twist))
           <> pulse 40 16 (fan Needle 4.4 aim 6 0.10)
    pressure = case bossPhase f of
      Undertow -> pulse 64 32 (ring Pearl (2.0+boost*0.5) (10+n) (-twist))
      Whirlpool -> pulse 48 16 (fan Needle (3.3+boost) aim 3 0.14) <> pulse 36 0 (ring Pearl (2.3+boost*0.5) (12+n) twist)
      Eclipse -> pulse 32 10 (fan Needle (3.6+boost) aim 4 0.12)
                 <> pulse 28 0 (ring Ember 2.4 (16+n) twist)
                 <> pulse 56 14 (ring Pearl 2.0 (14+n) (-twist))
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

-- Battle tracks surviving foes, surviving projectiles, killed foes, and impact spark points.
data Battle = Battle [Foe] [Shot] [Foe] [Point] !Int

resolve :: Battle -> Shot -> Battle
resolve (Battle fs0 live dead hits hitCnt) s@(Shot p _)
  | any (\f -> near (radius (kind f)) p (pos f)) fs0 = strike fs0
  | otherwise = Battle fs0 (s:live) dead hits hitCnt
  where
    hits' = if hitCnt < 12 then p : hits else hits
    strike [] = Battle fs0 (s:live) dead hits hitCnt
    strike (f:rest)
      | near (radius (kind f)) p (pos f) =
          let entryArmored = isBoss f && px (pos f) > 645 && hp f > 10 && mod (age f + hitCnt) 4 /= 0
          in if entryArmored
               then Battle (f { flash = 2 }:rest) live dead hits' (hitCnt+1)
               else if hp f <= 1
                 then Battle rest live (f:dead) hits' (hitCnt+1)
                 else Battle (f { hp = hp f-1, flash = 3 }:rest) live dead hits' (hitCnt+1)
      | otherwise =
          let Battle rest' live' dead' h' c' = strike rest
          in Battle (f:rest') live' dead' h' c'

stepShot :: Battle -> Shot -> Battle
stepShot b (Shot q v) =
  let p@(P x y) = add q v
  in if x >= -10 && x <= 756 && y >= 34 && y <= 376 then resolve b (Shot p v) else b

playerVolley :: Game -> Point -> [Point] -> [Shot]
playerVolley g p esc
  | focused g =
      let offsets = case spread g of
            0 -> [-3, 3]
            1 -> [-5, 0, 5]
            2 -> [-7, -2, 2, 7]
            3 -> [-9, -4, 0, 4, 9]
            _ -> [-11, -7, -3, 3, 7, 11]
          main = [Shot (add p (P 19 dy)) (P 16 0) | dy <- offsets]
      in main ++ escortShots 16
  | otherwise =
      let main = case spread g of
            0 -> [Shot (add p (P 19 (-4))) (P 13 0), Shot (add p (P 19 4)) (P 13 0)]
            1 -> [Shot (add p (P 19 (-3))) (P 13 (-2)), Shot (add p (P 21 0)) (P 14 0), Shot (add p (P 19 3)) (P 13 2)]
            2 -> [Shot (add p (P 19 0)) (P 14 dy) | dy <- [-3, -1, 0, 1, 3]]
            3 -> [Shot (add p (P 19 0)) (P 14 dy) | dy <- [-5, -3, -1, 0, 1, 3, 5]]
            _ -> [Shot (add p (P 19 0)) (P 15 dy) | dy <- [-6, -4, -2, -1, 0, 1, 2, 4, 6]]
      in main ++ escortShots 14
  where
    escortShots vx
      | overdrive g > 0 = concat [[Shot (add q (P 8 (-3))) (P vx 0), Shot (add q (P 8 3)) (P vx 0)] | q <- esc]
      | otherwise       = [Shot (add q (P 8 0)) (P vx 0) | q <- esc]

seekerSalvo :: Int -> Point -> [Shot]
seekerSalvo lv p = case lv of
  1 -> [Shot (add p (P 0 (-8))) (P 9 (-2)), Shot (add p (P 0 8)) (P 9 2)]
  2 -> [Shot (add p (P 0 (-10))) (P 9 (-3)), Shot (add p (P 4 0)) (P 10 0), Shot (add p (P 0 10)) (P 9 3)]
  _ -> [Shot (add p (P 0 (-12))) (P 9 (-4)), Shot (add p (P 2 (-4))) (P 10 (-1))
       , Shot (add p (P 2 4)) (P 10 1), Shot (add p (P 0 12)) (P 9 4)]

stepToward :: Int -> Point -> Point -> Point
stepToward spd (P tx ty) (P sx sy)
  | dist <= spd = P tx ty
  | otherwise   = P (sx + dx * spd `div` dist) (sy + dy * spd `div` dist)
  where
    dx = tx - sx; dy = ty - sy
    dist = max 1 (abs dx + abs dy)

advance :: Input -> Game -> Game
advance i before = result
  where
    g = if upgrade i then equip before else before
    didOverdrive = upgrade i && overdrive g > overdrive before
    t = tick g + 1
    n = stage g
    od = max 0 (overdrive g - 1)
    cast = special i && energy g >= 100 && not (caution t)
    burst = cast && not (focus i)
    beam = if cast && focus i then 78 else max 0 (lance g-1)
    P x y = pilot g
    motion = if focus i then 2 else 4 + speed g
    p = P (clamp 20 696 (x + horizontal i*motion)) (clamp 58 346 (y + vertical i*motion))
    shoot = firing i && reload g == 0
    reloadPeriod = if od > 0 then 2 else max 3 (5 - spread g `div` 2)
    formation = g { pilot = p, focused = focus i, trail = pushPath 36 p (trail g), overdrive = od }
    esc = escorts formation
    fired = if shoot then playerVolley formation p esc else []
    incoming = if caution t then []
               else foldr (\f acc -> let f' = moveFoe f in if px (pos f') > -50 then f':acc else acc) (wave n t) (foes g)
    prevBossPhases = [bossPhase f | f <- incoming, isBoss f]
    hasBlast = burst || (beam > 0 && mod beam 3 == 0)
    blast f | burst = 45 + reactor g*18
            | beam > 0 && mod beam 3 == 0 && px (pos f) >= px p - 8
                && abs (py (pos f)-py p) <= radius (kind f)+14 = 6 + reactor g*2
            | otherwise = 0
    Battle alive0 _ kills0 _ _
      | not hasBlast = Battle incoming [] [] [] 0
      | otherwise = foldr (\f (Battle al sp kl hs hc) ->
          let dmg = blast f; hp' = hp f - dmg
          in if hp' > 0 then Battle (if dmg == 0 then f:al else f { hp = hp', flash = 3 }:al) sp kl hs hc
             else Battle al sp (f { hp = hp' }:kl) hs hc) (Battle [] [] [] [] 0) incoming
    Battle afterShots bullets shotKills hits1 hc1 =
      foldl' stepShot (foldl' stepShot (Battle alive0 [] kills0 [] 0) fired) (shots g)
    launch = firing i && seeker g > 0 && missileWait g == 0
    seekerWaitPeriod = case seeker g of { 1 -> 24; 2 -> 19; _ -> 15 }
    stepMis targetFoes b m =
      let s@(Shot (P u v) _) = advanceMissile targetFoes m
      in if u < 746 && v >= 34 && v <= 372 then resolve b s else b
    launchedMissiles = if launch then seekerSalvo (seeker g) p else []
    bWithLaunch = foldl' (stepMis afterShots) (Battle afterShots [] shotKills hits1 hc1) launchedMissiles
    Battle alive rockets dead impactPts totalHits = foldl' (stepMis afterShots) bWithLaunch (missiles g)
    curBossPhases = [bossPhase f | f <- alive, isBoss f]
    phaseBroke = not (null curBossPhases) && prevBossPhases /= curBossPhases
    vanguardWon = any isElite dead
    won = any isBoss dead
    fruitAttacks = [c | f <- alive, Just c <- [cherry f]]
    newVolleys = foldMap (emitVolley n t p) alive
              <> foldMap (\c -> if fuse c == 0 then emitBlossom (fruit c) else mempty) fruitAttacks
    steppedBullets = if caution t then emptyPellets else stepPellets (hazards g) newVolleys
    -- Beam corridor vaporizes enemy bullets along the firing line.
    (afterBeamBullets, beamStars, beamCleared)
      | beam > 0 && mod beam 2 == 0 = clearPelletsNear 26 (add p (P 160 0)) steppedBullets
      | otherwise = (steppedBullets, [], 0)
    fullCancel = burst || phaseBroke || vanguardWon || won
    cancelledCount = if fullCancel then pelletsLength afterBeamBullets else beamCleared
    cancelStars = if fullCancel then pelletsToStars 96 beamStars afterBeamBullets else beamStars
    hostile0 = if fullCancel then emptyPellets else afterBeamBullets
    magnetRadius = if od > 0 then 190 else if focus i then 135 else 42
    magnetSpeed  = if od > 0 then 9 else 6
    driftCapsule q@(P cx cy)
      | near magnetRadius p q = stepToward magnetSpeed p q
      | otherwise = P (cx-2) cy
    vanguardDrops = concat [[pos f, add (pos f) (P 18 (-12))] | f <- dead, isElite f]
    drops = [driftCapsule q | q <- capsules g, px q > -15] ++ [pos f | f <- dead, prize f && not (isElite f)] ++ vanguardDrops
    collected = length (filter (near 28 p) drops)
    -- Homing gold stars from bullet cancels
    movedStars = takeStrict 120 ([stepToward 14 p s | s <- stars g] ++ cancelStars)
    (starsCollected, keptStars) = foldl' (\(cnt, acc) s -> if near 28 p s then (cnt+1, acc) else (cnt, s:acc)) (0 :: Int, []) movedStars
    vanguardCrates = [Crate (if lives g <= 2 then Repair else if charms g < 3 then PearlCharm else Reactor) (pos f) | f <- dead, isElite f]
    spawnCrate | t == 650 = [Crate Repair (P 728 (110 + mod (n*33+t) 185))]
               | t == 1490 = [Crate (if even n then PearlCharm else Reactor) (P 728 (110 + mod (n*33+t) 185))]
               | otherwise = []
    crates = [Crate item (driftCapsule q) | Crate item q <- cargo g, px q > -15] ++ spawnCrate ++ vanguardCrates
    salvaged = [item | Crate item q <- crates, near 28 p q]
    stock = min 3 (charms g + length (filter (==PearlCharm) salvaged))
    hurt = not burst && grace g == 0 && (anyPelletNear (coreRadius+pelletRadius) p hostile0
           || any (near (7+coreRadius) p . fruit) fruitAttacks
           || any (\f -> near (radius (kind f)+coreRadius) p (pos f) || inScoop p f
                        || maybe False (inRay p) (caramel f) || hitBroadsides p f) alive)
    -- Shield absorbs hit and deflect-clears nearby bullets into stars!
    shieldAbsorbed = hurt && shield g > 0
    (hostile, deflectStars, _)
      | shieldAbsorbed = clearPelletsNear 125 p hostile0
      | otherwise      = (hostile0, [], 0)
    grazed = if not hurt && grace g == 0 then countPelletsNear 22 p hostile else 0
    life = min 6 (lives g + length (filter (==Repair) salvaged)) - fromEnum (hurt && shield g == 0)
    revived = life == 0 && stock > 0
    -- Chain & Multiplier progression
    killChainGain = foldl' (\acc f -> acc + case kind f of
      Crab -> 4; Puffer -> 2; Vanguard _ -> 12; _ -> 1) 0 dead + (if phaseBroke then 16 else 0)
    rawChain
      | hurt && not shieldAbsorbed = 0
      | killChainGain > 0 || grazed > 0 = min 96 (chain g + killChainGain + min 3 grazed)
      | chainTimer g > 0 = chain g
      | mod t 4 == 0 = max 0 (chain g - 1)
      | otherwise = chain g
    nextChainTimer
      | hurt && not shieldAbsorbed = 0
      | killChainGain > 0 = 180
      | grazed > 0 = max (chainTimer g) 140
      | otherwise = max 0 (chainTimer g - 1)
    mult = min 8 (1 + rawChain `div` 8)
    points f = case kind f of
      Squid -> 100 * mult
      Puffer -> 250 * mult
      Crab -> 450 * mult
      Vanguard _ -> 2000 * n * mult
      _ -> 5000 * n * mult
    killScore = foldl' (\acc f -> acc + points f) 0 dead
    bonusScore = 50 * collected + (25 * starsCollected + 15 * cancelledCount + 20 * min 4 grazed) * mult
                 + (if phaseBroke then 1500 * mult else 0)
    energyGain = length dead * 4 + collected * 8 + min 2 grazed + starsCollected `div` 4 + fromEnum (mod t 5 == 0)
    shakeImpulse
      | won = 18
      | hurt && not shieldAbsorbed = 14
      | phaseBroke || vanguardWon || burst = 11
      | shieldAbsorbed || cast = 7
      | any (\f -> kind f == Crab || isElite f) dead = 4
      | otherwise = 0
    flag cond cue = if cond then bit (fromEnum cue) else 0
    cues = flag shoot Gun
       .|. flag launch Rocket
       .|. flag (not won && not (null dead)) Detonate
       .|. flag hurt Damage
       .|. flag (collected > 0 || starsCollected > 0 || not (null salvaged)) Collect
       .|. flag (gauge before /= gauge g || revived || didOverdrive) Install
       .|. flag (cast || phaseBroke || any specialBeat alive) Cannon
       .|. flag won Rupture
       .|. flag (totalHits > 0 && null dead && mod t 3 == 0) Hit
       .|. flag (grazed > 0 && mod t 3 == 0) Graze
       .|. flag (fullCancel || shieldAbsorbed) Cancel
    agedSparks = [Spark q (ttl-1) kindTag | Spark q ttl kindTag <- sparks g, ttl > 1]
    deathSparks = [Spark (pos f) 15 0 | f <- dead]
    hitSparks = [Spark hpPt 5 1 | hpPt <- take 4 impactPts]
    grazeSparks = [Spark (add p (P (if even t then 9 else -9) (if mod t 4 < 2 then -8 else 8))) 7 2 | grazed > 0 && even t]
    result = formation
      { phase = if won then (if n == finalStage then Clear else Port) else if life == 0 && not revived then Lost else Playing
      , tick = t, pilot = p, lives = if revived then 3 else life
      , grace = if revived then 180 else if shieldAbsorbed then 60 else if hurt then 110
                else if burst || phaseBroke then max 48 (grace g) else max 0 (grace g-1)
      , charms = stock - fromEnum revived, reactor = min 5 (reactor g + length (filter (==Reactor) salvaged))
      , cargo = [c | c@(Crate _ q) <- crates, not (near 28 p q)]
      , energy = if cast then 0 else min 100 (energy g + energyGain)
      , surge = if burst || revived || phaseBroke || vanguardWon then 35 else max 0 (surge g-1), lance = beam
      , shield = if hurt then max 0 (shield g - 1) else shield g
      , gauge = if collected == 0 then gauge g else 1 + mod (gauge g+collected-1) 5
      , score = score g + killScore + bonusScore
      , reload = if shoot then reloadPeriod else max 0 (reload g-1)
      , foes = alive, shots = bullets
      , hazards = if revived then emptyPellets else hostile
      , missiles = rockets
      , missileWait = if launch then seekerWaitPeriod else max 0 (missileWait g-1)
      , capsules = filter (not . near 28 p) drops
      , sparks = takeStrict 48 (deathSparks ++ hitSparks ++ grazeSparks ++ agedSparks)
      , stars = deflectStars ++ keptStars
      , chain = rawChain, chainTimer = nextChainTimer
      , shake = max (max 0 (shake g - 1)) shakeImpulse
      , cueBits = cues
      }
    specialBeat f = isBoss f && (age f == 84 || age f == 90 || age f == 178 ||
      let k = kind f; pLen = phrasePeriod k; frame = mod (age f) pLen
      in case heavyAttack k (age f) of
           Just Spoon   -> frame == pLen - 80
           Just Blossom -> frame == pLen - 94
           Just Brulee  -> frame == pLen - 125
           Nothing      -> False)
