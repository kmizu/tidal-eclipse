{-# LANGUAGE Strict #-}
module Main (main) where

import Control.Monad (unless)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Game
import Scene (renderScene, scene)
import Campaign (finalStage)

check :: String -> Bool -> IO ()
check name ok = unless ok (fail name)

main :: IO ()
main = do
  let start = step idle { confirm = True } initial
      at f g = g { foes = [f], shots = [Shot (pos f) (P 0 0) 1] }
      squid = mkFoe Squid (P 220 200) 200 0 1 True
      boss = mkFoe Pudding (P 610 200) 200 0 1 False
      popped = step idle (at squid start)
      pick g = step idle g { capsules = [pilot g] }
      armed = step idle { upgrade = True } (pick (pick start))
      strike g = step idle g { hazards = pelletsFromList [emit Needle (pilot g) 0 0] }
      protected = strike start { shield = 2, hazards = pelletsFromList
        [emit Needle (pilot start) 0 0, emit Pearl (add (pilot start) (P 40 0)) 0 0] }
      paused = step idle { pause = True } start
      leftmost = iterate (step idle { horizontal = -1 }) start !! 60
  check "start" (phase start == Playing && craft start == Kuroshio && rank start == Arcade)
  -- Title screen ship & difficulty selection
  let pickHayate = step idle { horizontal = 1 } initial
      pickGenbu  = step idle { horizontal = 1 } (step idle pickHayate)
      pickMild   = step idle { vertical = -1 } pickGenbu
      launchedGenbuMild = step idle { confirm = True } pickMild
  check "title screen selects craft and difficulty rank"
    (craft pickHayate == Hayate && craft pickGenbu == Genbu && rank pickMild == Mild
      && phase launchedGenbuMild == Playing && craft launchedGenbuMild == Genbu
      && lives launchedGenbuMild == 5 && charms launchedGenbuMild == 2 && shield launchedGenbuMild == 1)
  -- Hayate piercing center lance skewers two small foes in one bolt!
  let twoSquids = [mkFoe Squid (P 130 201) 204 0 1 False, mkFoe Squid (P 134 201) 204 0 1 False]
      hayateStart = launchGame Hayate Arcade
      skewered = step idle (hayateStart { foes = twoSquids, shots = [Shot (P 120 204) (P 14 0) (-1)] })
      skewered2 = step idle skewered
  check "hayate piercing lance destroys multiple small enemies"
    (length (foes skewered) <= 1 && null (foes skewered2) && not (null (shots skewered)))
  -- Hayate extended wave cannon & Genbu bullet-intercepting guardian bits
  let hayateBeam = step idle { special = True, focus = True } (hayateStart { foes = [squid] })
      genbuBits  = (launchGame Genbu Arcade) { options = 2, focused = True }
      bitPos     = head (escorts genbuBits)
      genbuBlock = step idle { focus = True } (genbuBits { hazards = pelletsFromList [emit Pearl bitPos 0 0] })
  check "hayate fires extended crimson wave cannon" (lance hayateBeam == 108)
  check "genbu guardian bits neutralize incoming enemy bullets"
    (pelletsNull (hazards genbuBlock) && lives genbuBlock == 3 && shield genbuBlock == 1)
  check "pause freezes simulation" (phase paused == Paused && step idle paused == paused)
  check "resume" (step idle { pause = True } paused == start)
  check "movement boundary" (px (pilot leftmost) == 20)
  check "one kill, one reward" (null (foes popped) && null (shots popped)
    && score popped == 100 && length (capsules popped) == 1)
  check "gauge cycles" (gauge (iterate pick start !! 6) == 1)
  let wing = step idle { upgrade = True } (iterate pick start !! 4)
      seeking = step idle { upgrade = True } (iterate pick start !! 5)
      launched = step idle { firing = True } seeking
  check "escort shoots alongside pilot" (length (escorts wing) == 1 &&
    length (shots (step idle { firing = True } wing)) == 3)
  check "guided missile salvo launches with separate sound" (length (missiles launched) == 2 &&
    Gun `elem` effects launched && Rocket `elem` effects launched && missileWait launched > 0)
  check "warning clears danger and still permits movement"
    (let safe = step idle { vertical = 1 } start { tick = bossTime-151, foes = [squid],
              hazards = pelletsFromList [emit Ember (pilot start) 0 0] }
     in caution (tick safe) && null (foes safe) && pelletsNull (hazards safe) && pilot safe /= pilot start)
  check "equip spread" (spread armed == 1 && gauge armed == 0
    && length (shots (step idle { firing = True } armed)) == 3)
  check "multi-layer shield absorbs hit and deflect-cancels nearby bullets into stars"
    (lives protected == 3 && shield protected == 1 && grace protected > 0
      && pelletsNull (hazards protected) && not (null (stars protected))
      && Cancel `elem` effects protected && lives (strike protected) == 3)
  let maxWeapon = start { spread = 4, options = 4 }
      wideVolley = step idle { firing = True } maxWeapon
      focusVolley = step idle { firing = True, focus = True } maxWeapon
      boosted = step idle { upgrade = True } (maxWeapon { gauge = 2, energy = 30 })
  check "max weapon fires 9-way wide + 4 escorts, and 6-bolt concentrated + spearhead escorts in focus"
    (length (escorts maxWeapon) == 4 && length (shots wideVolley) == 13 && length (shots focusVolley) == 10)
  check "pressing X on maxed slot triggers Overdrive boost"
    (overdrive boosted >= 359 && energy boosted >= 70 && Install `elem` effects boosted)
  let grazedStep = step idle (start { energy = 50, hazards = pelletsFromList [emit Pearl (add (pilot start) (P 12 0)) 0 0] })
      chained = step idle (at squid (start { chain = 24, chainTimer = 60 }))
  check "grazing near bullets charges energy and builds chain without taking damage"
    (lives grazedStep == 3 && chain grazedStep > 0 && energy grazedStep > 50)
  check "chain multiplier scales kill score"
    (multiplier chained >= 4 && score chained >= 400)
  let lost = strike (launchGame Hayate Mania) { lives = 1, charms = 0 }
      rescued = strike start { lives = 1 }
  check "revival consumes one charm and clears bullets" (lives rescued == 3 && charms rescued == 0
      && phase rescued == Playing && grace rescued == 180 && pelletsNull (hazards rescued))
  check "last hit preserves selected craft/rank on retry and X returns to title"
    (phase lost == Lost
      && step idle { confirm = True } lost == launchGame Hayate Mania
      && phase (step idle { upgrade = True } lost) == Title
      && craft (step idle { upgrade = True } lost) == Hayate)
  check "mid-stage vanguard arrives and cancels bullets into loot on defeat"
    (let vArrive = step idle start { tick = vanguardTime - 1 }
         vKill = step idle (at (mkFoe (Vanguard 1) (P 520 200) 200 0 1 True)
                   (start { hazards = pelletsFromList [emit Pearl (P 300 200) 0 0] }))
     in map kind (foes vArrive) == [Vanguard 1]
        && pelletsNull (hazards vKill) && not (null (stars vKill))
        && length (capsules vKill) == 2 && length (cargo vKill) == 1)
  check "boss arrives" (map kind (foes (step idle start { tick = bossTime-1 })) == [Pudding])
  check "first boss opens port" (phase (step idle (at boss start)) == Port)
  let thresh = (2 * bossHealth) `div` 3 + 1
      phaseBreakStep = step idle (at (boss { hp = thresh })
        (start { hazards = pelletsFromList [emit Needle (P 320 180) 0 0, emit Ember (P 360 220) 0 0] }))
  check "boss phase break shatters bullets into homing stars"
    (map bossPhase (foes phaseBreakStep) == [Whirlpool]
      && pelletsNull (hazards phaseBreakStep) && length (stars phaseBreakStep) == 2
      && Cancel `elem` effects phaseBreakStep && shake phaseBreakStep > 0)
  let slow = step idle { focus = True, horizontal = 1 } start { speed = 3 }
      surface offset = step idle start { hazards = pelletsFromList [emit Pearl (add (pilot start) (P offset 0)) 0 0] }
      petals h a = volley 1 bossTime (P 100 200) boss { hp = h, age = a }
  check "focus ignores speed upgrades" (focused slow && pilot slow == add (pilot start) (P 2 0))
  check "visible core collision boundary" (lives (surface 6) == 2 && lives (surface 7) == 3)
  check "phases follow remaining health" (map (\h -> bossPhase boss { hp = h }) [bossHealth, (2*bossHealth) `div` 3, bossHealth `div` 3]
     == [Undertow,Whirlpool,Eclipse])
  check "opening aimed fan" (length (petals bossHealth 138) == 9)
  check "ring overlaps fan on shared beat" (length (petals bossHealth 92) == 33)
  check "spiral rotates between bursts" (length (petals (bossHealth `div` 2) 90) == 5 && petals (bossHealth `div` 2) 90 /= petals (bossHealth `div` 2) 99)
  check "two final rings" (length (petals 30 88) == 13 && length (petals 30 99) == 13)
  check "no point-blank aimed volley" (null (volley 1 bossTime (P 545 200) boss { age = 92, hp = bossHealth }))
  check "subpixel motion"
    (map pelletAt (pelletsToList (iterate movePellets (pelletsFromList [emit Pearl (P 40 100) 0.5 0]) !! 6)) == [P 43 100])
  let windup = boss { age = 160 }
      incoming = boss { age = 252 }
  case (scoop windup, scoop incoming) of
    (Just (Mark y), Just (Sweep (P tip h))) -> do
      check "scoop holds the marked height" (h == y)
      check "warning is safe" (not (inScoop (P 100 y) windup))
      check "scoop reaches the marked lane" (tip < 100 && inScoop (P 100 y) incoming)
      check "vertical dodge clears spoon" (not (inScoop (P 100 (y+22)) incoming))
    _ -> fail "boss scoop sequence"
  let adm2 = mkFoe (Admiral 2) (P 600 205) 205 210 (maxHull 2) False
      adm3 = mkFoe (Admiral 3) (P 600 205) 205 160 (maxHull 3) False
      adm5 = mkFoe (Admiral 5) (P 600 205) 205 120 (maxHull 5) False
      adm10 = mkFoe (Admiral 10) (P 600 205) 205 90 100 False
  check "admiral flagships deploy telegraphed lance, laser, cluster, and broadsides"
    (scoop adm2 /= Nothing && caramel adm3 /= Nothing && cherry adm5 /= Nothing && not (null (broadsides adm10)))
  let bossAt a = moveFoe boss { age = a-1 }
      burst = step idle start { foes = [bossAt 505] }
  let walls = [ps | AnchorChain ps <- broadsides (bossAt 155)]
  check "broadside leaves the advertised passage open" (case walls of
    [ps@(p0@(P x _):_)] -> not (inChain (P x 146) (AnchorChain ps)) && inChain p0 (AnchorChain ps)
                           && not (hitBroadsides (P x 146) (bossAt 155)) && hitBroadsides p0 (bossAt 155)
    _ -> False)
  check "explosion and victory sounds" (Detonate `elem` effects popped && Rupture `elem` effects (step idle (at boss start)))
  case (cherry (bossAt 410), cherry (bossAt 474), cherry (bossAt 506)) of
    (Just launch, Just landed, Just ripe) -> do
      check "cherry telegraphs its burst position" (fruit launch /= landing launch
        && landing launch == fruit landed && fruit landed == fruit ripe && fuse ripe == 0)
      check "cherry releases 24 petals once"
        (length (filter ((== fruit ripe) . pelletAt) (pelletsToList (hazards burst))) == 24
        && cherry (bossAt 507) == Nothing)
    _ -> fail "cherry sequence"
  case (caramel (bossAt 710), caramel (bossAt 775)) of
    (Just warning, Just ray) -> do
      let y = rayHeight ray 100
          hit = step idle start { pilot = P 100 y, foes = [bossAt 774] }
      check "ray holds its telegraphed path" (nozzle warning == nozzle ray && raySlope warning == raySlope ray)
      check "ray warning is safe and active stripe deals damage" (not (inRay (P 100 y) warning)
        && inRay (P 100 y) ray && lives hit == 2 && not (inRay (P 100 (y+14)) ray))
      check "beam ends before recovery" (caramel (bossAt 810) == Nothing)
    _ -> fail "brulee sequence"
  check "scene generation across all crafts"
    (all (not . null . scene) [initial, pickHayate, pickGenbu, start, hayateBeam, genbuBlock, paused, popped, lost])
  ref <- newIORef []
  renderScene (\s -> modifyIORef' ref (s :)) genbuBlock
  streamed <- reverse <$> readIORef ref
  check "streaming renderScene matches pure scene" (streamed == scene genbuBlock)
  let dense = pelletsFromList [emit (toEnum (mod k 3)) (P (150 + mod (k*17) 500) (60 + mod (k*31) 280)) 0.25 0 | k <- [0..1499]]
  check "dense 1500-bullet buffer" (pelletsLength dense == 1500 && pelletsLength (movePellets dense) == 1500)
  let nova = step idle { special=True } start { foes = [squid], hazards = pelletsFromList [emit Ember (P 300 200) 0 0] }
      beam = step idle { special=True, focus=True } (start {foes=[squid]})
      salvaged = step idle start { cargo = [Crate PearlCharm (pilot start)] }
  check "nova cancels bullets into stars and spends energy"
    (pelletsNull (hazards nova) && not (null (stars nova)) && null (foes nova) && energy nova == 0 && surge nova > 0)
  check "focused special starts a beam" (lance beam == 78 && null (foes beam) && surge beam == 0)
  check "collect salvage once" (charms salvaged == 2 && null (cargo salvaged))
  let finish g = case wave (stage g) bossTime of
        [flag] -> step idle (at flag {pos=P 610 205,hp=1} g)
        _ -> error "expected one flagship at the end of this stage"
      next g = step idle {supply=Just Reactor} (finish g)
      fleet = take finalStage (iterate next (launchGame Hayate Arcade) { options=1 })
  check "ten sorties with persistent craft, gear, and scores" (map stage fleet == [1..10]
     && all ((==Playing) . phase) fleet && all ((==Hayate) . craft) fleet && all ((==1) . options) fleet
     && reactor (last fleet)==5 && score (last fleet) >= 225000)
  check "only last flagship ends campaign" (map (phase . finish) fleet == replicate 9 Port ++ [Clear])
  putStrLn "All game checks passed."
