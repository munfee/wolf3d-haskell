module Wolf3D.Data where

import Data.Vector qualified as V
import Data.Vector.Generic qualified as G
import Data.Word (Word16)
import Wolf3D.MapLoader

---------------------------------------------------------------------

data Facing = North | East | South | West deriving stock (Show, Eq)

newtype PlayerStart = PlayerStart {unFacing :: Facing}
  deriving stock (Show, Eq)

data GeoTile = Wall | Door | Floor deriving stock (Show, Eq)

data EnemyState = Dead | Static | Patrol deriving stock (Show, Eq)

data EnemyType
  = Guard EnemyState
  | Officer EnemyState
  | SS EnemyState
  | Dog EnemyState
  | Mutant EnemyState
  | Ghost EnemyState
  deriving stock (Show, Eq)

data BossType
  = Hitler
  | Fat
  | Schabbs
  | Gretel
  | TBoss
  | Spectre
  | Angel
  | Trans
  | Uber
  | Will
  | FakeHitler
  | Death
  deriving stock (Show, Eq)

data StaticObjectType = Deco | Special deriving stock (Show, Eq)

data ObjectTile
  = Player PlayerStart
  | StaticObject StaticObjectType
  | Enemy EnemyType
  | PushWall
  | Boss BossType
  | Empty
  deriving stock (Show, Eq)

data GameLevel = GameLevel
  { geo :: V.Vector GeoTile,
    objects :: V.Vector ObjectTile,
    levelWidth :: Word16
  }
  deriving stock (Show)

---------------------------------------------------------------------

class Tile a where
  wordToTile :: Word16 -> a

instance Tile GeoTile where
  wordToTile w
    | w <= 63 = Wall
    | w >= 90 && w <= 101 = Door
    | w >= 106 && w <= 143 = Floor
    | otherwise = error $ "Unknow word for Geo plane" <> show w

instance Tile ObjectTile where
  wordToTile 0 = Empty -- empty
  wordToTile 19 = Player (PlayerStart North) -- north
  wordToTile 20 = Player (PlayerStart East) -- east
  wordToTile 21 = Player (PlayerStart South) -- south
  wordToTile 22 = Player (PlayerStart West) -- west
  -- Special objects / bosses
  wordToTile 98 = PushWall -- pushable wall
  wordToTile 124 = Enemy (Guard Dead) -- dead guard
  wordToTile 106 = Boss Spectre -- Spectre, SoD
  wordToTile 107 = Boss Angel -- Angel, SoD
  wordToTile 125 = Boss Trans -- Trans, SoD
  wordToTile 142 = Boss Uber -- Uber, SoD
  wordToTile 143 = Boss Will -- Will, SoD
  wordToTile 160 = Boss FakeHitler -- Fake Hitler, Wolf
  wordToTile 161 = Boss Death -- Death, SoD
  wordToTile 178 = Boss Hitler -- Hitler, Wolf
  wordToTile 179 = Boss Fat -- Fat, Wolf
  wordToTile 196 = Boss Schabbs -- Schabbs, Wolf
  wordToTile 197 = Boss Gretel -- Gretel, Wolf
  wordToTile 214 = Boss TBoss -- Boss, Wolf
  wordToTile 215 = StaticObject Special -- Gift, Wolf
  wordToTile t
    | t >= 23 && t <= 74 = StaticObject Deco -- static object / decoration
    -- Guards
    | inRanges [(108, 111), (144, 147), (180, 183)] t = Enemy (Guard Static)
    | inRanges [(112, 115), (148, 151), (184, 187)] t = Enemy (Guard Patrol)
    -- Officers
    | inRanges [(116, 119), (152, 155), (188, 191)] t = Enemy (Officer Static)
    | inRanges [(120, 123), (156, 159), (192, 195)] t = Enemy (Officer Patrol)
    -- SS
    | inRanges [(126, 129), (162, 165), (198, 201)] t = Enemy (SS Static)
    | inRanges [(130, 133), (166, 169), (202, 205)] t = Enemy (SS Patrol)
    -- Dogs
    | inRanges [(134, 137), (170, 173), (206, 209)] t = Enemy (Dog Static)
    | inRanges [(138, 141), (174, 177), (210, 213)] t = Enemy (Dog Patrol)
    -- Mutants
    | inRanges [(216, 219), (234, 237), (252, 255)] t = Enemy (Mutant Static)
    | inRanges [(220, 223), (238, 241), (256, 259)] t = Enemy (Mutant Patrol)
    -- Ghosts
    | t >= 224 && t <= 227 = Enemy (Ghost Static)
    | otherwise = Empty
    where
      inRanges :: [(Word16, Word16)] -> Word16 -> Bool
      inRanges ranges x =
        any (\(lo, hi) -> x >= lo && x <= hi) ranges

---------------------------------------------------------------------

loadLevel :: Int -> IO GameLevel
loadLevel l = hydrateLevel <$> decodeMap l
  where
    hydrateLevel :: DecodedMap -> GameLevel
    hydrateLevel DecodedMap {plane0 = p0, plane1 = p1, width = w} =
      let geo' = V.map wordToTile $ G.convert p0
          objects' = V.map wordToTile $ G.convert p1
       in GameLevel {geo = geo', objects = objects', levelWidth = w}

-- playerStart :: DecodedMap -> PlayerStart
-- playerStart (DecodedMap {plane1 = p1, width' = w}) = go p1 0
--   where
--     iw = fromIntegral w :: Int
--     go :: [Word16] -> Int -> PlayerStart
--     go [] _ = error "Player not on map!"
--     go (x : xs) i =
--       let py = i `div` iw
--           px = i `mod` iw
--        in case wordToFacing x of
--             Nothing -> go xs (i + 1)
--             Just f -> PlayerStart px py f

-- wordToFacing 19 = pure North -- north
-- wordToFacing 20 = pure East -- east
-- wordToFacing 21 = pure South -- south
-- wordToFacing 22 = pure West -- west
-- wordToFacing _ = Nothing
