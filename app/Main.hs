{-# LANGUAGE RecordWildCards #-}

module Main where

import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO)
import Data.Foldable (for_)
import Data.Vector qualified as V
import Data.Word (Word8)
import Foreign.C (CInt)
import Foreign.C.String (withCString)
import SDL
import SDL.Raw.Video qualified as Raw
import Wolf3D.Data (loadLevel)
import Wolf3D.DebugRender
import Wolf3D.RayCast

---------------------------------------------------------------------

_GAME_SCALE :: V2 CInt
_GAME_SCALE = V2 320 200

---------------------------------------------------------------------

main :: IO ()
main = do
  level0 <- loadLevel 0

  initializeAll
  -- window <- createWindow "Wolf3d Haskell" defaultWindow
  -- renderer <- createRenderer window (-1) defaultRenderer
  -- rendererLogicalSize renderer $= Just _GAME_SCALE

  surface <- SDL.createRGBSurface _GAME_SCALE RGBA8888
  renderer <- SDL.createSoftwareRenderer surface

  -- Draw background
  SDL.rendererDrawColor renderer $= _FLOOR_COLOR
  SDL.clear renderer

  SDL.rendererDrawColor renderer $= shadeColor Shaded _FLOOR_COLOR
  SDL.fillRect renderer $
    let (V2 x y) = _GAME_SCALE
     in Just (SDL.Rectangle (P (V2 0 0)) (V2 x $ y `div` 2))

  for_
    (uncurry (rayCast level0) . playerVectors <$> playerCoord level0)
    (V.imapM_ $ render renderer)

  SDL.present renderer

  case surface of
    SDL.Surface rawSurface _ ->
      withCString "frame.bmp" $ \path -> do
        result <- Raw.saveBMP rawSurface path
        when (result /= 0) $
          fail "Failed to save BMP"

  SDL.destroyRenderer renderer
  SDL.freeSurface surface
  SDL.quit

render :: (MonadIO m) => Renderer -> Int -> DrawContent -> m ()
render renderer idx DrawContent {..} = do
  SDL.rendererDrawColor renderer $= shadeColor brightness (tileToColor tile)
  SDL.fillRect renderer $ Just (SDL.Rectangle (P (V2 (fromIntegral idx) drawStart')) (V2 1 drawDelta))
  where
    drawStart' = round drawStart
    drawEnd' = round drawEnd
    drawDelta = drawEnd' - drawStart' + 1

shadeColor :: Brightness -> V4 Word8 -> V4 Word8
shadeColor Bright color = color
shadeColor Shaded (V4 r g b a) = V4 (half r) (half g) (half b) a
  where
    half :: Word8 -> Word8
    half = (`div` 2)
