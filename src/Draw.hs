module Draw (drawWorld) where

import           Control.Lens
import qualified Data.IntMap.Strict        as IntMap
import           Geometry
import qualified Graphics.Gloss            as Gloss
import qualified Graphics.Gloss.Data.Color as Color
import           Menu
import           Object
import           Vector
import           World

translateFromWorldSpace :: (Rectangular a) => a -> Gloss.Picture -> Gloss.Picture
translateFromWorldSpace a = Gloss.translate x' y'
  where
    x' = a^.to toRect.pos.vec.x + (a^.to toRect.width / 2)
    y' = a^.to toRect.pos.vec.y + (a^.to toRect.height / 2)

drawPlayer :: Object -> Gloss.Picture
drawPlayer obj = translateFromWorldSpace obj (avatar (obj^.rect.height))
  where
    avatar :: Float -> Gloss.Picture
    avatar height = Gloss.Circle (height / 2)

drawPlatform :: Object -> Gloss.Picture
drawPlatform obj = translateFromWorldSpace obj platform
  where
    platform = Gloss.rectangleSolid (obj^.rect.width) (obj^.rect.height)

drawTile :: IntMap.IntMap Gloss.Picture -> Tile -> Gloss.Picture
drawTile images tile = translateFromWorldSpace (tile^.object) img
  where
    img = Gloss.Scale 0.286 0.286 $ images IntMap.! fromEnum (tile^.tileType)

drawAim :: Object -> Vector -> Gloss.Picture
drawAim p v = Gloss.line [middle p, v]

drawProjectile :: Object -> Gloss.Picture
drawProjectile obj = translateFromWorldSpace obj projectile
  where
    projectile = Gloss.circleSolid (obj^.rect.height)

drawMenu :: World -> IO Gloss.Picture
drawMenu world = return $ Gloss.pictures [drawBackground, drawTitle, drawButtons (world^.mapSize) (world^.menu)]
  where
    drawBackground :: Gloss.Picture
    drawBackground = let (width, height) = world^.mapSize in
                     Gloss.color Color.magenta (Gloss.rectangleSolid (fromIntegral width) (fromIntegral height))
    drawTitle :: Gloss.Picture
    drawTitle = Gloss.translate (-170) 0 $ Gloss.text (world^.menu.title)
    drawButton :: (Show a) => (Int, Int) -> Menu a -> Button a -> Gloss.Picture
    drawButton size menu button = let red = Gloss.color Color.red
                                      drawButton = Gloss.rectangleSolid (button^.rect.width) (button^.rect.height)
                                      text = Gloss.scale 0.25 0.25 $ Gloss.text (show (button^.action))
                                      textWidthAdjust = button^.rect.width * (-0.5) + 10
                                      textHeightAdjust = button^.rect.height * (-0.5) + 10
                                      textTranslate = Gloss.translate textWidthAdjust textHeightAdjust
                                      translate = translateFromWorldSpace button
                                      in
                                      translate $ red drawButton <> textTranslate text
    drawButtons :: (Show a) => (Int, Int) -> Menu a -> Gloss.Picture
    drawButtons size menu = Gloss.Pictures $ map (drawButton size menu) (menu^.buttons)

drawScene :: World -> IO Gloss.Picture
drawScene world = return $ Gloss.pictures $ drawProjectiles ++ drawPlatforms ++ drawTiles ++ [aimPicture, playerPicture]
  where
    drawPlatforms :: [Gloss.Picture]
    drawPlatforms = map (drawPlatform . view object) (world^.platforms)
    drawTiles :: [Gloss.Picture]
    drawTiles = map (drawTile (world^.images)) (world^.tiles)
    playerPicture :: Gloss.Picture
    playerPicture = drawPlayer (world^.player.object)
    aimPicture :: Gloss.Picture
    aimPicture = drawAim (world^.player.object) (world^.commands.aim)
    drawProjectiles :: [Gloss.Picture]
    drawProjectiles = map (drawProjectile . view object) (world^.projectiles)

drawWorld :: World -> IO Gloss.Picture
drawWorld world = if world^.paused
                     then drawMenu world
                     else drawScene world
