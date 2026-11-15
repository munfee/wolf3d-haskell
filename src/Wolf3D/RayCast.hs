{-# LANGUAGE NamedFieldPuns #-}

module Wolf3D.RayCast where

import Data.Vector (Vector)
import Data.Vector qualified as V
import Wolf3D.Data (GameLevel (..), GeoTile (..))

---------------------------------------------------------------------

type DoubleVector' = (Double, Double) -- (x,y)

type DirVector = DoubleVector'

type PlaneVector = DoubleVector'

type PosVector = DoubleVector'

type MapVector = (Int, Int)

type FOV = Double

data RayHitPlane = X | Y deriving stock (Show, Eq)

data RayResult = RayResult
  { wallPos :: MapVector,
    distance :: Double,
    rayHitPlane :: RayHitPlane
  }
  deriving stock (Show)

data Brightness = Bright | Shaded deriving stock (Show)

data DrawContent = DrawContent
  { drawStart :: Double,
    drawEnd :: Double,
    brightness :: Brightness,
    tile :: GeoTile -- TODO: Add wall/door types to map to textures
  }
  deriving stock (Show)

---------------------------------------------------------------------

_PLANE_SCALE :: FOV
_PLANE_SCALE = 0.66

_SCREEN_WIDTH :: Int
_SCREEN_WIDTH = 320

_SCREEN_HEIGHT :: Int
_SCREEN_HEIGHT = 200

---------------------------------------------------------------------

calcPlane :: DirVector -> FOV -> PlaneVector
calcPlane (x, y) fov = ((-y) * fov, x * fov)

rayCast :: GameLevel -> PosVector -> DirVector -> Vector DrawContent
rayCast level@GameLevel {geo, levelWidth} pos dir@(dirX, dirY) = V.generate _SCREEN_WIDTH go
  where
    (planeX, planeY) = calcPlane dir _PLANE_SCALE

    checkBrightness X = Bright
    checkBrightness _ = Shaded

    processRayResult :: RayResult -> DrawContent
    processRayResult (RayResult (mapX, mapY) dist plane) =
      let i = mapY * fromIntegral levelWidth + mapX
          tile = geo !! i
          sHeight = fromIntegral _SCREEN_HEIGHT
          lineHeight = sHeight / dist
          drawStart = max 0 $ (-lineHeight) / 2 + sHeight / 2
          drawEnd = min (sHeight - 1) $ lineHeight / 2 + sHeight / 2
          brightness' = checkBrightness plane
       in DrawContent drawStart drawEnd brightness' tile

    go :: Int -> DrawContent
    go i =
      let cameraX = (2 * (fromIntegral i :: Double) / fromIntegral _SCREEN_WIDTH :: Double) - 1
          rayDirX = dirX + planeX * cameraX
          rayDirY = dirY + planeY * cameraX
          rayResult = castRay level pos (rayDirX, rayDirY)
       in processRayResult rayResult

castRay :: GameLevel -> PosVector -> DirVector -> RayResult
castRay GameLevel {geo, levelWidth} (posX, posY) (rayDirX, rayDirY) = trace' (mapX, mapY) (sideDistX, sideDistY)
  where
    deltaDistX = abs (1 / rayDirX)
    deltaDistY = abs (1 / rayDirY)

    mapX, mapY :: Int
    mapX = floor posX
    mapY = floor posY

    (stepX, sideDistX) :: (Int, Double) =
      if rayDirX < 0 -- going West
        then (-1, (posX - fromIntegral mapX) * deltaDistX)
        else (1, (fromIntegral mapX + 1 - posX) * deltaDistX)
    (stepY, sideDistY) :: (Int, Double) =
      if rayDirY < 0 -- going North
        then (-1, (posY - fromIntegral mapY) * deltaDistY)
        else (1, (fromIntegral mapY + 1 - posY) * deltaDistY)

    trace' :: MapVector -> DoubleVector' -> RayResult
    trace' (!mapX', !mapY') (!sideDistX', !sideDistY') = case compare sideDistX' sideDistY' of
      LT -> check (mapX' + stepX, mapY') (sideDistX' + deltaDistX, sideDistY') X
      GT -> check (mapX', mapY' + stepY) (sideDistX', sideDistY' + deltaDistY) Y
      _ -> check (mapX' + stepX, mapY') (sideDistX' + deltaDistX, sideDistY') X -- Either works here, choosing x. This is aiming straight into a corner
      where
        check :: MapVector -> DoubleVector' -> RayHitPlane -> RayResult
        check !map' side@(!sideDistX'', !sideDistY'') !rayHit'
          | isSolid map' =
              let dist = case rayHit' of
                    X -> sideDistX'' - deltaDistX
                    _ -> sideDistY'' - deltaDistY
               in RayResult map' dist rayHit'
          | otherwise = trace' map' side
          where
            isSolid :: MapVector -> Bool
            isSolid (mapX'', mapY'') =
              let i = mapY'' * fromIntegral levelWidth + mapX''
                  tile = geo !! i -- TODO: Vector !!
               in tile == Wall || tile == Door -- TODO: Review wall later
