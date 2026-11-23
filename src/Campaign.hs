module Campaign where

data Formation = Line | Pincer | Convoy | Dive | Battery deriving (Eq, Show)
data Route = Route { waters, flagship :: String, sky, tide :: Int, orders :: [Formation] }

routes :: [Route]
routes =
  [ Route "黒潮海峡" "カラメル・リージェント" 0x193853 0x276678 [Line,Convoy,Line]
  , Route "朱鷺の干潟" "緋甲の海老武者" 0x573342 0x9b6259 [Pincer,Line,Dive]
  , Route "夜光貝の入江" "夜光法螺" 0x202745 0x415686 [Convoy,Battery,Pincer]
  , Route "翡翠環礁" "抹茶拳将" 0x193c40 0x337b68 [Dive,Pincer,Dive,Line]
  , Route "硝子の深海" "紫水母の女帝" 0x352c55 0x705788 [Battery,Convoy,Pincer,Dive]
  , Route "鉄火造船所" "鉄火蟹・紅蓮" 0x422a34 0x7f5149 [Battery,Pincer,Convoy,Battery]
  , Route "黄金の渦潮" "金鰻龍" 0x48402e 0x897344 [Dive,Convoy,Battery,Pincer]
  , Route "流氷回廊" "氷角の白鯨" 0x18364c 0x518797 [Pincer,Battery,Dive,Convoy]
  , Route "火口列島" "獅子蓑大将" 0x4c2537 0x935047 [Dive,Battery,Pincer,Battery]
  , Route "蝕の大海溝" "深淵将軍・黒蛸" 0x1c1830 0x51415f [Convoy,Dive,Battery,Pincer,Dive]
  ]

finalStage :: Int
finalStage = length routes

route :: Int -> Route
route n = routes !! (max 1 (min finalStage n) - 1)
