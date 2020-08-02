module Draw (drawWorld) where

import           Control.Lens
import qualified Graphics.Gloss as Gloss
import           Object
import           World

translateFromWorldSpace :: Object -> Gloss.Picture -> Gloss.Picture
translateFromWorldSpace obj = Gloss.Translate x y
  where
    x = obj^.posX + (obj^.width / 2)
    y = obj^.posY + (obj^.height / 2)

drawPlayer :: Object -> Gloss.Picture
drawPlayer obj = translateFromWorldSpace obj (avatar (obj^.height))
  where
    avatar :: Float -> Gloss.Picture
    avatar height = Gloss.Circle (height / 2)

drawPlatform :: Object -> Gloss.Picture
drawPlatform obj = translateFromWorldSpace obj platform
  where
    platform = Gloss.rectangleSolid (obj^.width) (obj^.height)

drawWorld :: World -> Gloss.Picture
drawWorld world = Gloss.pictures $ drawPlatforms ++ [drawPlayer (world^.player.playerObject)]
  where
    drawPlatforms :: [Gloss.Picture]
    drawPlatforms = map (drawPlatform . view platformObject) (world^.platforms)
