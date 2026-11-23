module Main (main) where

import Control.Monad (unless)
import Game
import Scene (scene)
import Campaign (finalStage)

check :: String -> Bool -> IO ()
check name ok = unless ok (fail name)

main :: IO ()
main = do
  let start = step idle { confirm = True } initial
      at f g = g { foes = [f], shots = [Shot (pos f) (0,0)] }
      squid = Foe Squid (220,200) 200 0 1 True
      boss = Foe Pudding (610,200) 200 0 1 False
      popped = step idle (at squid start)
      pick g = step idle g { capsules = [pilot g] }
      armed = step idle { upgrade = True } (pick (pick start))
      strike g = step idle g { hazards = [emit Needle (pilot g) 0 0] }
      protected = strike start { shield = True }
      paused = step idle { pause = True } start
      leftmost = iterate (step idle { horizontal = -1 }) start !! 60
  check "start" (phase start == Playing)
  check "pause freezes simulation" (phase paused == Paused && step idle paused == paused)
  check "resume" (step idle { pause = True } paused == start)
  check "movement boundary" (fst (pilot leftmost) == 20)
  check "one kill, one reward" (null (foes popped) && null (shots popped)
    && score popped == 100 && length (capsules popped) == 1)
  check "gauge cycles" (gauge (iterate pick start !! 6) == 1)
  let wing = step idle { upgrade = True } (iterate pick start !! 4)
      seeking = step idle { upgrade = True } (iterate pick start !! 5)
      launched = step idle { firing = True } seeking
  check "escort shoots alongside pilot" (length (escorts wing) == 1 &&
    length (shots (step idle { firing = True } wing)) == 2)
  check "guided missile launches with separate sound" (length (missiles launched) == 1 &&
    effects launched == [Gun,Rocket] && missileWait launched > 0)
  check "warning clears danger and still permits movement"
    (let safe = step idle { vertical = 1 } start { tick = bossTime-151, foes = [squid],
              hazards = [emit Ember (pilot start) 0 0] }
     in caution (tick safe) && null (foes safe) && null (hazards safe) && pilot safe /= pilot start)
  check "equip spread" (spread armed == 1 && gauge armed == 0
    && length (shots (step idle { firing = True } armed)) == 2)
  check "shield then grace" (lives protected == 3 && not (shield protected)
    && grace protected > 0 && lives (strike protected) == 3)
  let lost = strike start { lives = 1, charms = 0 }
      rescued = strike start { lives = 1 }
  check "revival consumes one charm and clears bullets" (lives rescued == 3 && charms rescued == 0
      && phase rescued == Playing && grace rescued == 180 && null (hazards rescued))
  check "last hit and restart" (phase lost == Lost && step idle { confirm = True } lost == start)
  check "boss arrives" (map kind (foes (step idle start { tick = bossTime-1 })) == [Pudding])
  check "first boss opens port" (phase (step idle (at boss start)) == Port)
  let slow = step idle { focus = True, horizontal = 1 } start { speed = 2 }
      surface offset = step idle start { hazards = [emit Pearl (add (pilot start) (offset,0)) 0 0] }
      petals h a = volley 1 bossTime (100,200) boss { hp = h, age = a }
  check "focus ignores speed upgrades" (focused slow && pilot slow == add (pilot start) (1,0))
  check "visible core collision boundary" (lives (surface 6) == 2 && lives (surface 7) == 3)
  check "phases follow remaining health" (map (\h -> bossPhase boss { hp = h }) [150,100,50]
     == [Undertow,Whirlpool,Eclipse])
  check "opening aimed fan" (length (petals bossHealth 138) == 9)
  check "ring overlaps fan on shared beat" (length (petals bossHealth 92) == 33)
  check "spiral rotates between bursts" (length (petals 75 90) == 5 && petals 75 90 /= petals 75 99)
  check "two final rings" (length (petals 30 88) == 13 && length (petals 30 99) == 13)
  check "no point-blank aimed volley" (null (volley 1 bossTime (545,200) boss { age = 92, hp = bossHealth }))
  check "subpixel motion" (map pelletAt (iterate movePellets [emit Pearl (40,100) 0.5 0] !! 6) == [(43,100)])
  let windup = boss { age = 160 }
      incoming = boss { age = 252 }
  case (scoop windup, scoop incoming) of
    (Just (Mark y), Just (Sweep (tip,h))) -> do
      check "scoop holds the marked height" (h == y)
      check "warning is safe" (not (inScoop (100,y) windup))
      check "scoop reaches the marked lane" (tip < 100 && inScoop (100,y) incoming)
      check "vertical dodge clears spoon" (not (inScoop (100,y+22) incoming))
    _ -> fail "boss scoop sequence"
  let bossAt a = moveFoe boss { age = a-1 }
      burst = step idle start { foes = [bossAt 505] }
  let walls = [ps | AnchorChain ps <- broadsides (bossAt 155)]
  check "broadside leaves the advertised passage open" (case walls of
    [ps@((x,y):_)] -> not (inChain (x,146) (AnchorChain ps)) && inChain (x,y) (AnchorChain ps)
    _ -> False)
  check "explosion and victory sounds" (effects popped == [Detonate] && Rupture `elem` effects (step idle (at boss start)))
  case (cherry (bossAt 410), cherry (bossAt 474), cherry (bossAt 506)) of
    (Just launch, Just landed, Just ripe) -> do
      check "cherry telegraphs its burst position" (fruit launch /= landing launch
        && landing launch == fruit landed && fruit landed == fruit ripe && fuse ripe == 0)
      check "cherry releases 24 petals once" (length (filter ((== fruit ripe) . pelletAt) (hazards burst)) == 24
        && cherry (bossAt 507) == Nothing)
    _ -> fail "cherry sequence"
  case (caramel (bossAt 710), caramel (bossAt 775)) of
    (Just warning, Just ray) -> do
      let y = rayHeight ray 100
          hit = step idle start { pilot = (100,y), foes = [bossAt 774] }
      check "ray holds its telegraphed path" (nozzle warning == nozzle ray && raySlope warning == raySlope ray)
      check "ray warning is safe and active stripe deals damage" (not (inRay (100,y) warning)
        && inRay (100,y) ray && lives hit == 2 && not (inRay (100,y+14) ray))
      check "beam ends before recovery" (caramel (bossAt 810) == Nothing)
    _ -> fail "brulee sequence"
  check "scene generation" (all (not . null . scene) [initial,start,paused,popped,lost])
  let nova = step idle { special=True } start { foes = [squid], hazards = [emit Ember (pilot start) 0 0] }
      beam = step idle { special=True, focus=True } (start {foes=[squid]})
      salvaged = step idle start { cargo = [(PearlCharm,pilot start)] }
  check "nova clears bullets and spends energy" (null (hazards nova) && null (foes nova) && energy nova == 0 && surge nova > 0)
  check "focused special starts a beam" (lance beam == 72 && null (foes beam) && surge beam == 0)
  check "collect salvage once" (charms salvaged == 2 && null (cargo salvaged))
  let finish g = case wave (stage g) bossTime of
        [flag] -> step idle (at flag {pos=(610,205),hp=1} g)
        _ -> error "expected one flagship at the end of this stage"
      next g = step idle {supply=Just Reactor} (finish g)
      fleet = take finalStage (iterate next start { options=1 })
  check "ten sorties with persistent gear and scores" (map stage fleet == [1..10]
     && all ((==Playing) . phase) fleet && all ((==1) . options) fleet
     && reactor (last fleet)==5 && score (last fleet)==225000)
  check "only last flagship ends campaign" (map (phase . finish) fleet == replicate 9 Port ++ [Clear])
  putStrLn "All game checks passed."
