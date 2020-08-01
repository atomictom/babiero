module Draw (drawWorld) where

import           Control.Lens
import qualified Graphics.Gloss as Gloss
import           Shape
import           World

drawPlayer :: Shape -> Gloss.Picture
drawPlayer shape = Gloss.Translate (shape^.posX) (shape^.posY) (avatar (shape^.height))
  where
    avatar :: Float -> Gloss.Picture
    avatar height = Gloss.Circle (height / 2)

drawPlatform :: Shape -> Gloss.Picture
drawPlatform shape = Gloss.Translate (shape^.posX) (shape^.posY) platform
  where
    platform = Gloss.rectangleSolid (shape^.width) (shape^.height)

drawWorld :: World -> Gloss.Picture
drawWorld world = Gloss.pictures $ drawPlatforms ++ [drawPlayer (world^.player.playerShape)]
  where
    drawPlatforms :: [Gloss.Picture]
    drawPlatforms = map (drawPlatform . view platformShape) (world^.platforms)
