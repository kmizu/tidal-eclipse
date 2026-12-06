{-# LANGUAGE Strict #-}
module Game (module Game, module Pellet) where

import Data.Bits (bit, testBit, (.|.))
import Data.List (foldl')
import Campaign
import Pellet

data Phase = Title | Playing | Paused | Port | Lost | Clear deriving (Eq, Show)
data Supply = Repair | PearlCharm | Reactor deriving (Eq, Show)
data Craft = Kuroshio | Hayate | Genbu deriving (Eq, Enum, Bounded, Show)
data Rank = Mild | Arcade | Mania deriving (Eq, Enum, Bounded, Show)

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

-- Positive power = normal shot; negative power (-d) = piercing lance dealing d damage through non-bosses.
data Shot = Shot Point Point Int deriving (Eq, Show)
-- Spark kind: 0 = explosion, 1 = bullet impact, 2 = graze/intercept lightning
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
  , craft :: Craft, rank :: Rank, menuWait :: Int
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
  , craft = Kuroshio, rank = Arcade, menuWait = 0
  , gauge = 0, speed = 0, spread = 0, shield = 0, reload = 0
  , foes = [], shots = [], hazards = emptyPellets, capsules = [], focused = False
  , options = 0, seeker = 0, missileWait = 0, trail = End, missiles = []
  , sparks = [], stars = [], cueBits = 0
  , stage = 1, charms = 1, reactor = 1, energy = 100, surge = 0, lance = 0
  , overdrive = 0, chain = 0, chainTimer = 0, shake = 0, cargo = [] }

launchGame :: Craft -> Rank -> Game
launchGame c r = initial
  { phase = Playing
  , craft = c
  , rank = r
  , lives = if r == Mild then 5 else 3
  , charms = if r == Mild then 2 else 1
  , shield = if c == Genbu then 1 else 0 }

cycleEnum :: (Enum a, Bounded a, Eq a) => Int -> a -> a
cycleEnum dir x
  | dir > 0   = if x == maxBound then minBound else succ x
  | dir < 0   = if x == minBound then maxBound else pred x
  | otherwise = x

-- One deterministic 1/60-second transition. Action buttons are rising edges.
step :: Input -> Game -> Game
step i g = case phase g of
  Title
    | confirm i -> launchGame (craft g) (rank g)
    | dir == 0 -> g { menuWait = 0, cueBits = 0 }
    | prevDir == dir && waitRem > 0 -> g { menuWait = (waitRem - 1) * 16 + (dir + 8), cueBits = 0 }
    | horizontal i /= 0 ->
        g { craft = cycleEnum (horizontal i) (craft g), menuWait = 12 * 16 + (dir + 8), cueBits = bit (fromEnum Collect) }
    | otherwise ->
        g { rank = cycleEnum (vertical i) (rank g), menuWait = 12 * 16 + (dir + 8), cueBits = bit (fromEnum Collect) }
    where
      dir = signum (horizontal i) * 3 + signum (vertical i)
      prevDir = (menuWait g `mod` 16) - 8
      waitRem = menuWait g `div` 16
  Lost
    | confirm i -> launchGame (craft g) (rank g)
    | upgrade i -> initial { craft = craft g, rank = rank g, cueBits = bit (fromEnum Collect) }
  Clear
    | confirm i -> launchGame (craft g) (rank g)
    | upgrade i -> initial { craft = craft g, rank = rank g, cueBits = bit (fromEnum Collect) }
  Port | Just item <- supply i -> resupply item g
       | confirm i -> resupply Repair g
  Paused | pause i -> g { phase = Playing }
  Playing | pause i -> g { phase = Paused }
          | otherwise -> advance i g
  _ -> g

resupply :: Supply -> Game -> Game
resupply item g = initial
  { phase = Playing, craft = craft g, rank = rank g
  , stage = stage g + 1, score = score g
  , lives = min 6 (lives g + if item == Repair then 3 else 1)
  , charms = min 3 (charms g + fromEnum (item == PearlCharm))
  , reactor = min 5 (reactor g + fromEnum (item == Reactor))
  , speed = speed g, spread = spread g, options = options g, shield = shield g, seeker = seeker g
  , gauge = gauge g, grace = 90 }

isBoss, isElite :: Foe -> Bool
isBoss f = case kind f of { Pudding -> True; Admiral _ -> True; _ -> False }
isElite f = case kind f of { Vanguard _ -> True; _ -> False }

bossHealth :: Int
bossHealth = 600

maxHull :: Int -> Int
maxHull n = bossHealth + (n-1)*190

vanguardHull :: Int -> Int
vanguardHull n = 145 + n*40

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

maxShieldFor :: Craft -> Int
maxShieldFor Genbu = 4
maxShieldFor _     = 3

slotMaxed :: Game -> Int -> Bool
slotMaxed g slot = case slot of
  1 -> speed g >= 4
  2 -> spread g >= 4
  3 -> shield g >= maxShieldFor (craft g)
  4 -> options g >= 4
  5 -> seeker g >= 3
  _ -> False

equip :: Game -> Game
equip g = case gauge g of
  1 | speed g < 4   -> g { gauge = 0, speed = speed g + 1 }
    | otherwise     -> boost
  2 | spread g < 4  -> g { gauge = 0, spread = spread g + 1 }
    | otherwise     -> boost
  3 | shield g < maxShd -> g { gauge = 0, shield = shield g + 1 }
    | otherwise     -> boost
  4 | options g < 4 -> g { gauge = 0, options = options g + 1 }
    | otherwise     -> boost
  5 | seeker g < 3  -> g { gauge = 0, seeker = seeker g + 1 }
    | otherwise     -> boost
  _ -> g
  where
    maxShd = maxShieldFor (craft g)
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

-- Escort formations vary by Craft:
--   Kuroshio: trail-following snake (wide) / nose spearhead (focus)
--   Hayate  : swept wingmen (wide) / lock-on turret formation (focus)
--   Genbu   : 360° orbiting guardian bits (wide) / front bullet-blocking wall (focus)
escorts :: Game -> [Point]
escorts g
  | cnt <= 0 = []
  | craft g == Genbu =
      if focused g
        then take cnt [ add p (P 24 (-9)), add p (P 24 9), add p (P 20 (-23)), add p (P 20 23) ]
        else [ let ang = fromIntegral (tick g) * 0.075 + 2 * pi * fromIntegral idx / fromIntegral cnt :: Double
               in add p (P (round (36 * cos ang)) (round (32 * sin ang)))
             | idx <- [0 .. cnt - 1] ]
  | craft g == Hayate =
      if focused g
        then take cnt [ add p (P 4 (-16)), add p (P 4 16), add p (P (-8) (-28)), add p (P (-8) 28) ]
        else take cnt [ add (pathAt 6 p tr) (P (-8) (-20)), add (pathAt 6 p tr) (P (-8) 20)
                      , add (pathAt 12 p tr) (P (-18) (-36)), add (pathAt 12 p tr) (P (-18) 36) ]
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
phrasePeriod (Admiral 10) = 250
phrasePeriod (Admiral _) = 280
phrasePeriod _ = 300

heavyAttack :: Kind -> Int -> Maybe Dessert
heavyAttack Pudding a = Just (dessert a)
heavyAttack (Admiral n) a
  | a < 110 = Nothing
  | n == 10 = Just $ case (a `div` 250) `mod` 3 of { 0 -> Spoon; 1 -> Blossom; _ -> Brulee }
  | n == 2 || n == 4 || n == 9 = Just $ if even (a `div` 280) then Spoon else Blossom
  | n == 3 || n == 6 || n == 8 = Just $ if even (a `div` 280) then Brulee else Spoon
  | otherwise = Just $ if even (a `div` 280) then Blossom else Brulee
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
  | otherwise = Just (Sweep (P (720 - 20 * min (frame - sweepF) (pLen - 1 - frame)) height))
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
          tx = 210 + mod (cyc * 71) 200
          ty = 118 + mod (cyc * 47) 160
          x = sx + (tx-sx)*u `div` 64
          y = sy + (ty-sy)*u `div` 64 - u*(64-u) `div` 18
      in Just (Cherry (P x y) (P tx ty) (96 - elapsed))
  where
    k = kind f; a = age f; pLen = phrasePeriod k
    elapsed = mod a pLen - (pLen - 190)

emitBlossomScaled :: Double -> Point -> Volley
emitBlossomScaled vScale p = go (0 :: Int)
  where
    go 8 = mempty
    go n = let petal = fromIntegral n * (pi / 4)
           in pushPellet (emit Needle p (2.45 * vScale) petal)
           <> pushPellet (emit Ember p (1.85 * vScale) (petal - 0.11))
           <> pushPellet (emit Ember p (1.85 * vScale) (petal + 0.11))
           <> go (n + 1)

blossom :: Point -> [Pellet]
blossom p = pelletsToList (runVolley (emitBlossomScaled 1.0 p))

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

-- Anchor/curtain chains unfold from the flagship bow, leaving a generous passage early on.
data Broadside = Rangefinder Int | AnchorChain [Point] deriving (Eq, Show)

broadsideHalfGap :: Foe -> Int
broadsideHalfGap f = case kind f of
  Pudding -> 37
  Admiral n | n <= 3 -> 36 | n <= 7 -> 32 | otherwise -> 29
  _ -> 34

broadsideSpecs :: Foe -> [(Int, Int)]
broadsideSpecs f = case kind f of
  Pudding -> [(90, 146), (178, 258)] ++ eclipseWall 400 198
  Admiral n -> [(84, 136 + mod (n * 41) 128)] ++ eclipseWall 380 (132 + mod (n * 59 + age f `div` 380 * 83) 136)
  _ -> []
  where
    eclipseWall period gap
      | bossPhase f == Eclipse && age f >= 360 = [((age f `div` period) * period + 40, gap)]
      | otherwise = []

broadsides :: Foe -> [Broadside]
broadsides f
  | not (isBoss f) = []
  | otherwise = concatMap salvo (broadsideSpecs f)
  where
    halfGap = broadsideHalfGap f
    salvo (start, gap)
      | elapsed >= -54 && elapsed < 0 = [Rangefinder gap]
      | elapsed < 0 || elapsed > 146 = []
      | otherwise = [AnchorChain [P x (origin+(row-origin)*opening `div` 28)
                                 | row <- [48,60..360], abs (row-gap) > halfGap]]
      where
        elapsed = age f - start
        opening = min 28 elapsed
        x = 545 - elapsed * 4
        ~origin = flagshipHeight (kind f) (lane f) start + 16

hasActiveChain :: Foe -> Bool
hasActiveChain f = isBoss f && any (\(start, _) -> let e = age f - start in e >= -12 && e <= 140) (broadsideSpecs f)

inChain :: Point -> Broadside -> Bool
inChain _ (Rangefinder _) = False
inChain p (AnchorChain links) = any (near (5+coreRadius) p) links

hitBroadsides :: Point -> Foe -> Bool
hitBroadsides p f
  | not (isBoss f) = False
  | otherwise = any hitSalvo (broadsideSpecs f)
  where
    halfGap = broadsideHalfGap f
    hitSalvo (start, gap) =
      let elapsed = age f - start
          x = 545 - elapsed * 4
      in elapsed >= 0 && elapsed <= 146 && abs (px p - x) <= 5 + coreRadius &&
         let opening = min 28 elapsed
             origin = flagshipHeight (kind f) (lane f) start + 16
             checkRow row
               | row > 360 = False
               | abs (row - gap) > halfGap && near (5 + coreRadius) p (P x (origin + (row - origin) * opening `div` 28)) = True
               | otherwise = checkRow (row + 12)
         in checkRow 48

advanceMissile :: [Foe] -> Shot -> Shot
advanceMissile fs (Shot q@(P x y) (P _ vy) dmg) = Shot (add q v) v dmg
  where
    findTarget [] bd by' = (bd, by')
    findTarget (f : rest) bd by' =
      let P u h = pos f; d = u - x + abs (h - y)
      in if u >= x - 20 && (d < bd || (d == bd && h < by'))
           then findTarget rest d h else findTarget rest bd by'
    (bestDist, targetY) = findTarget fs maxBound 0
    dy = if bestDist == maxBound then vy - signum vy else clamp (-6) 6 (vy + 2 * signum (targetY - y))
    v = P 10 dy

waveRank :: Rank -> Int -> Int -> [Foe]
waveRank rnk n t
  | t == bossTime =
      let h0 = maxHull n
          h  = if rnk == Mild then (h0 * 4) `div` 5 else h0
      in [mkFoe (if n == 1 then Pudding else Admiral n) (P 775 205) 205 0 h False]
  | t == vanguardTime =
      let vh = vanguardHull n
      in [mkFoe (Vanguard n) (P 760 202) 202 0 (if rnk == Mild then (vh * 4) `div` 5 else vh) True]
  | t >= bossTime || caution t || t < 36 || slot >= count || offset /= 0 = []
  | otherwise =
      let formation = orderAt (route n) group
          k | n > 1 && formation == Battery && even slot = Crab
            | n > 1 && formation == Convoy && (slot == 1 || slot == 4) = Puffer
            | mod group 4 == 2 && even slot = Crab
            | mod group 3 == 1 = Puffer
            | otherwise = Squid
          health = case k of
            Crab   -> 5 + n
            Puffer -> 3 + (n - 1) `div` 2
            _      -> 1 + n `div` 4
          base = 94 + mod (group*73 + (n-1)*29) 182
          y | n == 1 && formation == Line = base
            | otherwise = case formation of
                Pincer -> if even slot then 104 else 296
                Dive -> 94 + mod (slot*37 + group*29) 182
                Battery -> if even slot then base else 396-base
                Convoy -> clamp 72 332 (base + (slot-2)*12)
                Line -> base
          hasPrize = slot == 0 || (n >= 4 && slot == 3)
      in [mkFoe k (P 748 y) y (slot*7) health hasPrize]
  where
    groupPeriod = (if rnk == Mild then 168 else if rnk == Mania then 128 else 152) - 3 * (n - 1)
    (group,within) = divMod (t-36) groupPeriod
    (slot,offset) = divMod within (21 - (n-1) `div` 3)
    baseCount = if n <= 2 then 4 else if n <= 5 then 5 else if n <= 8 then 6 else 7
    count = if rnk == Mild then max 3 (baseCount - 1) else if rnk == Mania then baseCount + 1 else baseCount

wave :: Int -> Int -> [Foe]
wave = waveRank Arcade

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
        in P nx (drift 74 46)
      Pudding -> P (max 610 (x-2)) (flagshipHeight Pudding (lane f) a)
      Admiral n -> P (max 590 (x-3)) (flagshipHeight (Admiral n) (lane f) a)

-- Rank-aware enemy volley generator; early stages start gentle and ramp up smoothly.
emitVolleyRank :: Rank -> Int -> Int -> Point -> Foe -> Volley
emitVolleyRank rnk n t p@(P ux uy) f
  | x > 706 || x < 18 || near 60 p muzzle = mempty
  | otherwise = case kind f of
      Squid
        | mod a squidPeriod == 34 ->
            let sides = if rnk == Mania then (if late then 2 else 1)
                        else if n <= 2 && not late then 0
                        else if n >= 7 && late then 2 else 1
            in fan Needle (vScale * (2.35 + boost)) aim sides 0.18
      Puffer
        | mod a pufferPeriod == 42 ->
            let baseCnt = if rnk == Mild then 6 + n else if rnk == Mania then 12 + n else 8 + n
                cnt = if late then baseCnt + 2 else baseCnt
            in ring Pearl (vScale * (1.85 + boost * 0.8)) cnt (fromIntegral a * 0.025)
        | late && n >= 4 && mod a pufferPeriod == 64 ->
            fan Needle (vScale * 2.75) aim 1 0.15
      Crab
        | let m = mod a 108, m == 52 || m == 68 || (n >= 4 && m == 84) ->
            pushPellet (emit Ember (add muzzle (P 0 (-12))) (vScale * 2.75) (pi - 0.13))
            <> pushPellet (emit Ember (add muzzle (P 0 12)) (vScale * 2.75) (pi + 0.13))
      Vanguard lv | a > 45 ->
        let vSpd = vScale * (2.3 + fromIntegral lv * 0.07)
            rCnt = (if rnk == Mild then 6 else 8) + lv
        in pulse (if rnk == Mild then 52 else 42) 0 (fan Needle vSpd aim (if lv <= 2 then 1 else 2) 0.16)
           <> pulse 64 32 (ring Pearl (vScale * (1.85 + fromIntegral lv * 0.05)) rCnt twist)
      Pudding | a > 75 -> bossPattern (bossPhase f)
      Admiral level | a > 75 -> signature level <> pressure
      _ -> mempty
  where
    late = t >= bossTime `div` 2
    rankN = n - 1
    boost = fromIntegral rankN * 0.065
    vScale = case rnk of
      Mild   -> if n <= 3 then 0.72 else 0.80
      Arcade -> if n == 1 then 0.78 else if n <= 3 then 0.84 else if n <= 6 then 0.92 else 1.0
      Mania  -> 1.08
    squidPeriod  = (if rnk == Mild then 108 else if rnk == Mania then 78 else 96) - rankN * 2
    pufferPeriod = (if rnk == Mild then 98  else if rnk == Mania then 70 else 86) - rankN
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
    signature level = case level of
      2 -> pulse 58 0 (fan Needle (vScale*3.0) (aim-0.17) 2 0.10) <> pulse 58 22 (fan Needle (vScale*3.0) (aim+0.17) 2 0.10)
      3 -> pulse 11 0 (ring Pearl (vScale*2.15) 4 twist) <> pulse 64 32 (fan Ember (vScale*2.9) aim 1 0.16)
      4 -> pulse 76 0 (fan Ember (vScale*3.2) aim 2 0.15) <> pulse 76 14 (fan Ember (vScale*3.2) aim 2 0.15) <> pulse 76 40 (ring Pearl (vScale*2.0) 12 (-twist))
      5 -> pulse 38 0 (ring Pearl (vScale*2.0) 16 twist <> ring Needle (vScale*2.65) 8 (-twist))
      6 -> pulse 34 0 (fan Ember (vScale*3.2) (pi+0.28*sin twist) 5 0.10)
      7 -> pulse 9 0 (fan Pearl (vScale*3.0) (pi+0.55*sin (fromIntegral a/21)) 2 0.11)
      8 -> pulse 52 0 (fan Pearl (vScale*3.8) aim 4 0.12) <> pulse 52 24 (ring Needle (vScale*2.0) 16 twist)
      9 -> pulse 12 0 (ring Ember (vScale*2.7) 7 twist) <> pulse 54 27 (fan Needle (vScale*3.7) aim 4 0.12)
      _ -> pulse 14 0 (ring Pearl (vScale*2.55) 8 twist <> ring Ember (vScale*2.0) 6 (-twist))
           <> pulse 52 22 (fan Needle (vScale*3.9) aim 5 0.11)
    pressure = case bossPhase f of
      Undertow  -> if rnk == Mania then pulse 72 36 (ring Pearl 2.2 (10+n) (-twist)) else mempty
      Whirlpool -> pulse 72 24 (fan Needle (vScale*(2.7+boost)) aim 2 0.16)
      Eclipse   -> pulse 50 16 (fan Needle (vScale*(3.0+boost)) aim 3 0.14)
                <> pulse 88 44 (ring Ember (vScale*2.15) (12+n) twist)
    bossPattern Undertow =
      pulse 46 0 (fan Needle (vScale*2.8) aim 4 0.13)
      <> pulse 72 20 (ring Pearl (vScale*1.85) 24 twist)
    bossPattern Whirlpool =
      pulse 9 0 (ring Pearl (vScale*2.15) 5 twist)
      <> pulse 83 38 (fan Needle (vScale*3.0) aim 3 0.12)
    bossPattern Eclipse =
      pulse 22 0 (ring Ember (vScale*2.25) 13 twist)
      <> pulse 22 11 (ring Pearl (vScale*1.85) 13 (-twist))
      <> pulse 92 32 (fan Needle (vScale*3.1) aim 2 0.14)

emitVolley :: Int -> Int -> Point -> Foe -> Volley
emitVolley = emitVolleyRank Arcade

volley :: Int -> Int -> Point -> Foe -> [Pellet]
volley n t p f = pelletsToList (runVolley (emitVolley n t p f))

data Battle = Battle [Foe] [Shot] [Foe] [Point] !Int

resolve :: Battle -> Shot -> Battle
resolve (Battle fs0 live dead hits hitCnt) s@(Shot p _ rawPow)
  | any (\f -> near (radius (kind f)) p (pos f)) fs0 = strike fs0
  | otherwise = Battle fs0 (s:live) dead hits hitCnt
  where
    dmg = abs rawPow
    pierces = rawPow < 0
    hits' = if hitCnt < 12 then p : hits else hits
    strike [] = Battle fs0 (s:live) dead hits hitCnt
    strike (f:rest)
      | near (radius (kind f)) p (pos f) =
          let entryArmored = isBoss f && px (pos f) > 645 && hp f > 10 && mod (age f + hitCnt) 4 /= 0
              canPierce = pierces && not (isBoss f || isElite f)
          in if entryArmored
               then Battle (f { flash = 2 }:rest) live dead hits' (hitCnt+1)
               else if hp f <= dmg
                 then if canPierce
                        then resolve (Battle rest live (f:dead) hits' (hitCnt+1)) s
                        else Battle rest live (f:dead) hits' (hitCnt+1)
                 else if canPierce
                        then let Battle rest' live' dead' h' c' = resolve (Battle rest live dead hits' (hitCnt+1)) s
                             in Battle (f { hp = hp f - dmg, flash = 3 }:rest') live' dead' h' c'
                        else Battle (f { hp = hp f - dmg, flash = 3 }:rest) live dead hits' (hitCnt+1)
      | otherwise =
          let Battle rest' live' dead' h' c' = strike rest
          in Battle (f:rest') live' dead' h' c'

stepShot :: Battle -> Shot -> Battle
stepShot b (Shot q v pow) =
  let p@(P x y) = add q v
  in if x >= -10 && x <= 756 && y >= 34 && y <= 376 then resolve b (Shot p v pow) else b

aimVelocity :: Int -> Point -> [Foe] -> Point
aimVelocity spd (P ox oy) fs = case findBest fs maxBound (P spd 0) of
  v -> v
  where
    findBest [] _ bestV = bestV
    findBest (f:rest) bd bestV =
      let P tx ty = pos f; dx = tx - ox; dy = ty - oy; d = abs dx + abs dy
      in if dx > -30 && d < bd
           then let dist = max 1.0 (sqrt (fromIntegral (dx*dx + dy*dy) :: Double))
                    vx = max 6 (round (fromIntegral spd * fromIntegral dx / dist))
                    vy = clamp (-10) 10 (round (fromIntegral spd * fromIntegral dy / dist))
                in findBest rest d (P vx vy)
           else findBest rest bd bestV

playerVolley :: Game -> [Foe] -> Point -> [Point] -> [Shot]
playerVolley g targetFoes p esc = case craft g of
  Kuroshio
    | focused g ->
        let offsets = case spread g of
              0 -> [-3, 3]; 1 -> [-5, 0, 5]; 2 -> [-7, -2, 2, 7]
              3 -> [-9, -4, 0, 4, 9]; _ -> [-11, -7, -3, 3, 7, 11]
        in [Shot (add p (P 19 dy)) (P 16 0) 1 | dy <- offsets] ++ escortStraight 16 1
    | otherwise ->
        let main = case spread g of
              0 -> [Shot (add p (P 19 (-4))) (P 13 0) 1, Shot (add p (P 19 4)) (P 13 0) 1]
              1 -> [Shot (add p (P 19 (-3))) (P 13 (-2)) 1, Shot (add p (P 21 0)) (P 14 0) 1, Shot (add p (P 19 3)) (P 13 2) 1]
              2 -> [Shot (add p (P 19 0)) (P 14 dy) 1 | dy <- [-3, -1, 0, 1, 3]]
              3 -> [Shot (add p (P 19 0)) (P 14 dy) 1 | dy <- [-5, -3, -1, 0, 1, 3, 5]]
              _ -> [Shot (add p (P 19 0)) (P 15 dy) 1 | dy <- [-6, -4, -2, -1, 0, 1, 2, 4, 6]]
        in main ++ escortStraight 14 1

  Hayate
    | focused g ->
        -- Piercing high-speed center lances + auto-aiming lock-on escort turrets!
        let lanceRows = case spread g of
              0 -> [-3, 3]; 1 -> [-5, 0, 5]; 2 -> [-6, -2, 2, 6]
              3 -> [-8, -3, 0, 3, 8]; _ -> [-9, -5, -2, 2, 5, 9]
            main = [Shot (add p (P 22 dy)) (P 19 0) (-1) | dy <- lanceRows]
            lockEsc = concat
              [ let v = aimVelocity 17 q targetFoes
                in if overdrive g > 0
                     then [Shot (add q (P 8 (-3))) v 1, Shot (add q (P 8 3)) v 1]
                     else [Shot (add q (P 8 0)) v 1]
              | q <- esc ]
        in main ++ lockEsc
    | otherwise ->
        let centerLances = [Shot (add p (P 22 (-3))) (P 18 0) (-1), Shot (add p (P 22 3)) (P 18 0) (-1)]
            wings = case spread g of
              0 -> []
              1 -> [Shot (add p (P 16 (-6))) (P 16 (-2)) 1, Shot (add p (P 16 6)) (P 16 2) 1]
              2 -> [Shot (add p (P 16 (signum dy * 6))) (P 16 dy) 1 | dy <- [-3, -1, 1, 3]]
              3 -> [Shot (add p (P 16 (signum dy * 6))) (P 17 dy) 1 | dy <- [-4, -2, -1, 1, 2, 4]]
              _ -> [Shot (add p (P 16 (signum dy * 6))) (P 17 dy) 1 | dy <- [-5, -3, -2, -1, 1, 2, 3, 5]]
        in centerLances ++ wings ++ escortStraight 17 1

  Genbu
    | focused g ->
        -- Heavy 2-damage emerald buster shells concentrated dead ahead!
        let rows = case spread g of
              0 -> [0]; 1 -> [-5, 5]; 2 -> [-7, 0, 7]; 3 -> [-9, -3, 3, 9]; _ -> [-11, -5, 0, 5, 11]
        in [Shot (add p (P 20 dy)) (P 14 0) 2 | dy <- rows] ++ escortStraight 14 1
    | otherwise ->
        let main = case spread g of
              0 -> [Shot (add p (P 20 0)) (P 12 0) 2]
              1 -> [Shot (add p (P 20 (-5))) (P 12 (-1)) 2, Shot (add p (P 20 5)) (P 12 1) 2]
              2 -> [Shot (add p (P 20 0)) (P 13 dy) 2 | dy <- [-2, 0, 2]]
              3 -> [Shot (add p (P 20 0)) (P 13 dy) 2 | dy <- [-4, -1, 1, 4]]
              _ -> [Shot (add p (P 20 0)) (P 13 dy) 2 | dy <- [-5, -3, 0, 3, 5]]
        in main ++ escortStraight 13 1
  where
    escortStraight vx pow
      | overdrive g > 0 = concat [[Shot (add q (P 8 (-3))) (P vx 0) pow, Shot (add q (P 8 3)) (P vx 0) pow] | q <- esc]
      | otherwise       = [Shot (add q (P 8 0)) (P vx 0) pow | q <- esc]

seekerSalvo :: Craft -> Int -> Point -> [Shot]
seekerSalvo cr lv p =
  let pow = if cr == Genbu then 2 else 1
  in case lv of
    1 -> [Shot (add p (P 0 (-8))) (P 9 (-2)) pow, Shot (add p (P 0 8)) (P 9 2) pow]
    2 -> [Shot (add p (P 0 (-10))) (P 9 (-3)) pow, Shot (add p (P 4 0)) (P 10 0) pow, Shot (add p (P 0 10)) (P 9 3) pow]
    _ -> [Shot (add p (P 0 (-12))) (P 9 (-4)) pow, Shot (add p (P 2 (-4))) (P 10 (-1)) pow
         , Shot (add p (P 2 4)) (P 10 1) pow, Shot (add p (P 0 12)) (P 9 4) pow]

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
    cr = craft g
    rnk = rank g
    t = tick g + 1
    n = stage g
    od = max 0 (overdrive g - 1)
    cast = special i && energy g >= 100 && not (caution t)
    burst = cast && not (focus i)
    beamDur = if cr == Hayate then 108 else 78
    beam = if cast && focus i then beamDur else max 0 (lance g-1)
    P x y = pilot g
    baseSpd = case cr of { Hayate -> 5; Genbu -> 3; Kuroshio -> 4 }
    focSpd  = if cr == Hayate then 3 else 2
    motion = if focus i then focSpd else baseSpd + speed g
    p = P (clamp 20 696 (x + horizontal i*motion)) (clamp 58 346 (y + vertical i*motion))
    shoot = firing i && reload g == 0
    baseReload = case cr of
      Hayate -> max 2 (4 - spread g `div` 2)
      Genbu  -> max 4 (6 - spread g `div` 2)
      _      -> max 3 (5 - spread g `div` 2)
    reloadPeriod = if od > 0 then max 2 (baseReload - 2) else baseReload
    formation = g { pilot = p, focused = focus i, trail = pushPath 36 p (trail g), overdrive = od }
    esc = escorts formation
    incoming = if caution t then []
               else foldr (\f acc -> let f' = moveFoe f in if px (pos f') > -50 then f':acc else acc) (waveRank rnk n t) (foes g)
    fired = if shoot then playerVolley formation incoming p esc else []
    prevBossPhases = [bossPhase f | f <- incoming, isBoss f]
    hasBlast = burst || (beam > 0 && mod beam 3 == 0)
    novaBase = if cr == Genbu then 75 + reactor g*24 else 50 + reactor g*18
    beamDmg  = (if cr == Hayate then 8 else 6) + reactor g*2
    blast f | burst = novaBase
            | beam > 0 && mod beam 3 == 0 && px (pos f) >= px p - 8
                && abs (py (pos f)-py p) <= radius (kind f)+16 = beamDmg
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
    rawSeekWait = case seeker g of { 1 -> 24; 2 -> 19; _ -> 15 }
    seekerWaitPeriod = if cr == Hayate then rawSeekWait - 4 else rawSeekWait
    stepMis targetFoes b m =
      let s@(Shot (P u v) _ _) = advanceMissile targetFoes m
      in if u < 746 && v >= 34 && v <= 372 then resolve b s else b
    launchedMissiles = if launch then seekerSalvo cr (seeker g) p else []
    bWithLaunch = foldl' (stepMis afterShots) (Battle afterShots [] shotKills hits1 hc1) launchedMissiles
    Battle alive rockets dead impactPts totalHits = foldl' (stepMis afterShots) bWithLaunch (missiles g)
    curBossPhases = [bossPhase f | f <- alive, isBoss f]
    phaseBroke = not (null curBossPhases) && prevBossPhases /= curBossPhases
    vanguardWon = any isElite dead
    won = any isBoss dead
    fruitAttacks = [c | f <- alive, Just c <- [cherry f]]
    vBlossom = if rnk == Mild then 0.78 else if rnk == Mania then 1.05 else if n <= 2 then 0.82 else 0.94
    -- Pause boss bullet volleys during early-stage broadside walls so PASSAGE navigation stays fair!
    canVolley f = not (rnk /= Mania && n <= 5 && hasActiveChain f)
    newVolleys = foldMap (\f -> if canVolley f then emitVolleyRank rnk n t p f else mempty) alive
              <> foldMap (\c -> if fuse c == 0 then emitBlossomScaled vBlossom (fruit c) else mempty) fruitAttacks
    steppedBullets = if caution t then emptyPellets else stepPellets (hazards g) newVolleys
    -- Beam corridor vaporizes enemy bullets along the firing line.
    (afterBeamBullets, beamStars, beamCleared)
      | beam > 0 && mod beam 2 == 0 = clearPelletsNear 28 (add p (P 160 0)) steppedBullets
      | otherwise = (steppedBullets, [], 0)
    -- Genbu's orbiting/front-wall guardian bits neutralize enemy bullets on contact!
    (afterBitBullets, bitSparksPts, bitCleared)
      | cr == Genbu && not (null esc) = clearPelletsAtPoints 13 esc afterBeamBullets
      | otherwise = (afterBeamBullets, [], 0)
    fullCancel = burst || phaseBroke || vanguardWon || won
    cancelledCount = if fullCancel then pelletsLength afterBitBullets else beamCleared + bitCleared
    cancelStars = if fullCancel then pelletsToStars 96 beamStars afterBitBullets else beamStars
    hostile0 = if fullCancel then emptyPellets else afterBitBullets
    magnetRadius = if od > 0 then 190 else if focus i then 140 else 44
    magnetSpeed  = if od > 0 then 9 else 6
    driftCapsule q@(P cx cy)
      | near magnetRadius p q = stepToward magnetSpeed p q
      | otherwise = P (cx-2) cy
    vanguardDrops = concat [[pos f, add (pos f) (P 18 (-12))] | f <- dead, isElite f]
    drops = [driftCapsule q | q <- capsules g, px q > -15] ++ [pos f | f <- dead, prize f && not (isElite f)] ++ vanguardDrops
    collected = length (filter (near 28 p) drops)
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
    shieldAbsorbed = hurt && shield g > 0
    (hostile, deflectStars, _)
      | shieldAbsorbed = clearPelletsNear 135 p hostile0
      | otherwise      = (hostile0, [], 0)
    grazeRad = if cr == Hayate then 28 else if cr == Genbu then 24 else 22
    grazed = if not hurt && grace g == 0 then countPelletsNear grazeRad p hostile else 0
    life = min 6 (lives g + length (filter (==Repair) salvaged)) - fromEnum (hurt && shield g == 0)
    revived = life == 0 && stock > 0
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
    rankScore scaleVal = if rnk == Mania then (scaleVal * 3) `div` 2 else scaleVal
    points f = rankScore $ case kind f of
      Squid -> 100 * mult
      Puffer -> 250 * mult
      Crab -> 450 * mult
      Vanguard _ -> 2000 * n * mult
      _ -> 5000 * n * mult
    killScore = foldl' (\acc f -> acc + points f) 0 dead
    bonusScore = rankScore (50 * collected + (25 * starsCollected + 15 * cancelledCount + 20 * min 4 grazed) * mult
                 + (if phaseBroke then 1500 * mult else 0))
    energyGain = length dead * 4 + collected * 8 + min 2 grazed + starsCollected `div` 4 + fromEnum (mod t 5 == 0)
    shakeImpulse
      | won = 18
      | hurt && not shieldAbsorbed = 14
      | phaseBroke || vanguardWon || burst = 11
      | shieldAbsorbed || cast = 7
      | any (\f -> kind f == Crab || isElite f) dead = 4
      | otherwise = 0
    novaGrace = if cr == Genbu then 90 else 55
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
       .|. flag ((grazed > 0 || bitCleared > 0) && mod t 3 == 0) Graze
       .|. flag (fullCancel || shieldAbsorbed) Cancel
    agedSparks = [Spark q (ttl-1) kindTag | Spark q ttl kindTag <- sparks g, ttl > 1]
    deathSparks = [Spark (pos f) 15 0 | f <- dead]
    hitSparks = [Spark hpPt 5 1 | hpPt <- take 4 impactPts]
    bitSparks = [Spark bp 6 2 | bp <- bitSparksPts]
    grazeSparks = [Spark (add p (P (if even t then 9 else -9) (if mod t 4 < 2 then -8 else 8))) 7 2 | grazed > 0 && even t]
    result = formation
      { phase = if won then (if n == finalStage then Clear else Port) else if life == 0 && not revived then Lost else Playing
      , tick = t, pilot = p, lives = if revived then 3 else life
      , grace = if revived then 180 else if shieldAbsorbed then 65 else if hurt then 110
                else if burst then max novaGrace (grace g)
                else if phaseBroke then max 48 (grace g) else max 0 (grace g-1)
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
      , sparks = takeStrict 48 (deathSparks ++ hitSparks ++ bitSparks ++ grazeSparks ++ agedSparks)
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
