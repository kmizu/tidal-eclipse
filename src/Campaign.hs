{-# LANGUAGE Strict #-}
module Campaign where

import Data.Array (Array, listArray, (!))

data Formation = Line | Pincer | Convoy | Dive | Battery deriving (Eq, Show)
data Route = Route
  { waters, flagship, stageTitle, clearTitle, cautionTitle :: String
  , sky, tide :: Int, orders :: Array Int Formation, orderCount :: Int }

mkRoute :: Int -> String -> String -> Int -> Int -> [Formation] -> Route
mkRoute idx w fl sk td os =
  let pad2 n = [toEnum (48 + div n 10), toEnum (48 + mod n 10)]
      force s = foldr seq s s
      st = force (pad2 idx ++ " / 10   " ++ w)
      cnt = length os
  in Route (force w) (force fl) st (force (st ++ "   CLEAR")) (force ("敵旗艦   /   " ++ fl))
           sk td (listArray (0, cnt - 1) os) cnt

routes :: Array Int Route
routes = listArray (1, finalStage)
  [ mkRoute 1  "黒潮海峡" "カラメル・リージェント" 0x193853 0x276678 [Line,Convoy,Line]
  , mkRoute 2  "朱鷺の干潟" "緋甲の海老武者" 0x573342 0x9b6259 [Pincer,Line,Dive]
  , mkRoute 3  "夜光貝の入江" "夜光法螺" 0x202745 0x415686 [Convoy,Battery,Pincer]
  , mkRoute 4  "翡翠環礁" "抹茶拳将" 0x193c40 0x337b68 [Dive,Pincer,Dive,Line]
  , mkRoute 5  "硝子の深海" "紫水母の女帝" 0x352c55 0x705788 [Battery,Convoy,Pincer,Dive]
  , mkRoute 6  "鉄火造船所" "鉄火蟹・紅蓮" 0x422a34 0x7f5149 [Battery,Pincer,Convoy,Battery]
  , mkRoute 7  "黄金の渦潮" "金鰻龍" 0x48402e 0x897344 [Dive,Convoy,Battery,Pincer]
  , mkRoute 8  "流氷回廊" "氷角の白鯨" 0x18364c 0x518797 [Pincer,Battery,Dive,Convoy]
  , mkRoute 9  "火口列島" "獅子蓑大将" 0x4c2537 0x935047 [Dive,Battery,Pincer,Battery]
  , mkRoute 10 "蝕の大海溝" "深淵将軍・黒蛸" 0x1c1830 0x51415f [Convoy,Dive,Battery,Pincer,Dive]
  ]

finalStage :: Int
finalStage = 10

route :: Int -> Route
route n = routes ! max 1 (min finalStage n)

orderAt :: Route -> Int -> Formation
orderAt r group = orders r ! mod group (orderCount r)
