{-# LANGUAGE RecordWildCards #-}

module Wolf3D.DebugRender where

import Data.Vector qualified as V
import Data.Word (Word8)
import Foreign.C (CInt)
import SDL
import Wolf3D.Data
import Wolf3D.RayCast (DirVector, PosVector)

---------------------------------------------------------------------

_TILE_SIZE :: CInt
_TILE_SIZE = 3

_DEBUG_TILE_VECTOR :: V2 CInt
_DEBUG_TILE_VECTOR = V2 3 3

_WALL_COLOR :: V4 Word8
_WALL_COLOR = V4 255 0 0 255

_DOOR_COLOR :: V4 Word8
_DOOR_COLOR = V4 234 221 202 255

_FLOOR_COLOR :: V4 Word8
_FLOOR_COLOR = V4 0 0 255 255

---------------------------------------------------------------------

type Arrow = (Point V2 CInt, Point V2 CInt)

type Body = Point V2 CInt

data PlayerSpawn = PlayerSpawn
  { tilePosition :: V2 Int,
    facing :: Facing
  }

---------------------------------------------------------------------

renderMapToAscii :: GameLevel -> String
renderMapToAscii GameLevel {geo = g, objects = o, levelWidth = w} =
  let planes = zip (V.toList g) (V.toList o)
   in unlines $ chunk $ map chooseTile planes
  where
    chooseTile :: (GeoTile, ObjectTile) -> Char
    chooseTile (geoTile, Empty) = geoTileToChar geoTile
    chooseTile (_, objectTile) = objectTileToChar objectTile

    geoTileToChar :: GeoTile -> Char
    geoTileToChar Wall = '#'
    geoTileToChar Door = '+'
    geoTileToChar Floor = '.'

    objectTileToChar :: ObjectTile -> Char
    objectTileToChar Empty = ' '
    objectTileToChar (Player ps) = playerStartToChar ps
    objectTileToChar (StaticObject Deco) = '*'
    objectTileToChar (StaticObject Special) = 'I'
    objectTileToChar PushWall = 'P'
    objectTileToChar (Boss boss) = bossToChar boss
    objectTileToChar (Enemy enemy) = enemyToChar enemy

    playerStartToChar :: PlayerStart -> Char
    playerStartToChar (PlayerStart North) = '^'
    playerStartToChar (PlayerStart East) = '>'
    playerStartToChar (PlayerStart West) = '<'
    playerStartToChar _ = 'v'

    enemyToChar :: EnemyType -> Char
    enemyToChar (Guard Dead) = 'x'
    enemyToChar (Guard Static) = 'g'
    enemyToChar (Guard Patrol) = 'G'
    enemyToChar (Officer Dead) = 'x'
    enemyToChar (Officer Static) = 'o'
    enemyToChar (Officer Patrol) = 'O'
    enemyToChar (SS Dead) = 'x'
    enemyToChar (SS Static) = 's'
    enemyToChar (SS Patrol) = 'S'
    enemyToChar (Dog Dead) = 'x'
    enemyToChar (Dog Static) = 'd'
    enemyToChar (Dog Patrol) = 'D'
    enemyToChar (Mutant Dead) = 'x'
    enemyToChar (Mutant Static) = 'm'
    enemyToChar (Mutant Patrol) = 'M'
    enemyToChar (Ghost _) = 'X'

    bossToChar :: BossType -> Char
    bossToChar Hitler = 'H'
    bossToChar Fat = 'F'
    bossToChar Schabbs = 'C'
    bossToChar Gretel = 'G'
    bossToChar TBoss = 'B'
    bossToChar Spectre = 'S'
    bossToChar Angel = 'A'
    bossToChar Trans = 'T'
    bossToChar Uber = 'U'
    bossToChar Will = 'W'
    bossToChar FakeHitler = 'f'
    bossToChar Death = 'D'

    chunk :: String -> [String]
    chunk [] = []
    chunk tiles =
      let (chunk', xs) = splitAt (fromIntegral w) tiles
       in chunk' : chunk xs

geoColorMap :: GameLevel -> V.Vector (Rectangle CInt, V4 Word8)
geoColorMap GameLevel {geo, levelWidth} = V.imap setRect geo
  where
    _MAP_SIZE = fromIntegral levelWidth

    setRect :: Int -> GeoTile -> (Rectangle CInt, V4 Word8)
    setRect idx tile =
      let x = fromIntegral idx `mod` _MAP_SIZE * _TILE_SIZE
          y = fromIntegral idx `div` _MAP_SIZE * _TILE_SIZE
          rectangle = SDL.Rectangle (P (V2 x y)) (V2 _TILE_SIZE _TILE_SIZE)
       in (rectangle, tileToColor tile)

playerCoord :: GameLevel -> Maybe PlayerSpawn
playerCoord GameLevel {objects, levelWidth} = do
  idx <- V.findIndex isPlayer objects
  setPlayer (objects V.! idx) idx
  where
    isPlayer (Player _) = True
    isPlayer _ = False

    setPlayer :: ObjectTile -> Int -> Maybe PlayerSpawn
    setPlayer (Player (PlayerStart facing)) idx =
      let x = idx `mod` fromIntegral levelWidth
          y = idx `div` fromIntegral levelWidth
          tilePosition = V2 x y
       in pure PlayerSpawn {..}
    setPlayer _ _ = Nothing

playerArrow :: PlayerSpawn -> (Body, Arrow)
playerArrow = setPosition
  where
    _TILE_CENTER = _TILE_SIZE `div` 2

    _ARROW_LENGTH :: CInt
    _ARROW_LENGTH = 6

    setPosition :: PlayerSpawn -> (Body, Arrow)
    setPosition PlayerSpawn {..} =
      let (V2 x' y') = tilePosition
          x = fromIntegral x' * _TILE_SIZE
          y = fromIntegral y' * _TILE_SIZE
          body@(P coord) = P $ V2 (x + _TILE_CENTER) (y + _TILE_CENTER)
       in case facing of
            North -> (body, (body, P $ coord + V2 0 (-_ARROW_LENGTH)))
            South -> (body, (body, P $ coord + V2 0 _ARROW_LENGTH))
            East -> (body, (body, P $ coord + V2 _ARROW_LENGTH 0))
            West -> (body, (body, P $ coord + V2 (-_ARROW_LENGTH) 0))

playerVectors :: PlayerSpawn -> (PosVector, DirVector)
playerVectors PlayerSpawn {..} =
  let (V2 x' y') = tilePosition
      x = fromIntegral x' + 0.5
      y = fromIntegral y' + 0.5
      posVector = (x, y)
   in case facing of
        North -> (posVector, (0, -1))
        South -> (posVector, (0, 1))
        East -> (posVector, (1, 0))
        West -> (posVector, (-1, 0))

tileToColor :: GeoTile -> V4 Word8
tileToColor Wall = _WALL_COLOR
tileToColor Floor = _FLOOR_COLOR
tileToColor Door = _DOOR_COLOR
