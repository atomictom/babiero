module Draw (drawWorld) where

import qualified Graphics.Gloss as Gloss
import           Shape
import           World

drawWorld :: World -> Gloss.Picture
drawWorld world = Gloss.pictures [ drawPlatform (platformShape (platform world))
                            , drawPlayer (playerShape (player world)) ]
  where
    avatar :: Float -> Gloss.Picture
    avatar = Gloss.Circle
    drawPlayer :: Shape -> Gloss.Picture
    drawPlayer (Shape x y _ height) = Gloss.Translate x y (avatar height)
    drawPlatform :: Shape -> Gloss.Picture
    drawPlatform (Shape x y width height) = Gloss.Translate x y (Gloss.rectangleSolid width height)

