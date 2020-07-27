module Draw (drawWorld) where

import           Control.Lens
import qualified Graphics.Gloss as Gloss
import           Shape
import           World

drawPlayer :: Shape -> Gloss.Picture
drawPlayer shape = Gloss.Translate (shape^.posX) (shape^.posY) (avatar (shape^.height))
  where
    avatar :: Float -> Gloss.Picture
    avatar = Gloss.Circle

drawPlatform :: Shape -> Gloss.Picture
drawPlatform shape = Gloss.Translate (shape^.posX) (shape^.posY) platform
  where
    platform = Gloss.rectangleSolid (shape^.width) (shape^.height)

drawWorld :: World -> Gloss.Picture
drawWorld world = Gloss.pictures [ drawPlatform (world^.platform.platformShape)
                                 , drawPlayer (world^.player.playerShape) ]

