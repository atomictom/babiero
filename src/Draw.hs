module Draw (drawWorld) where

import qualified Graphics.Gloss as Gloss
import           Shape
import           World

drawPlayer :: Shape -> Gloss.Picture
drawPlayer shape = Gloss.Translate (posX shape) (posY shape) (avatar (height shape))
  where
    avatar :: Float -> Gloss.Picture
    avatar = Gloss.Circle

drawPlatform :: Shape -> Gloss.Picture
drawPlatform shape = Gloss.Translate (posX shape) (posY shape) platform
  where
    platform = Gloss.rectangleSolid (width shape) (height shape)

drawWorld :: World -> Gloss.Picture
drawWorld world = Gloss.pictures [ drawPlatform (platformShape (platform world))
                                 , drawPlayer (playerShape (player world)) ]

